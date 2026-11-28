module defs;

import std.conv : ConvException;
import std.regex;
import std.utf : toUTF32;
import std.path : relativePath;

import import_manager;
import gir.alias_;
import gir.base;
import gir.constant;
import gir.enumeration;
import gir.func;
import gir.member;
import gir.param;
import gir.repo;
import gir.property;
import gir.structure;
import gir.type_node;
import std_includes;
import utils;
import xml_patch;
import xml_tree;

/*
 * Binding generation logic:
 * loadDefFiles - Loads each definition file and populates Defs.repos and patches for the XML patches
 *
 * loadRepos - Loads the GIR files, applies XML patches, fixup(), resolve(), verify()
 *   For each repo:
 *     Loads GIR XML file
 *     Apply global XML patches
 *     Apply repo XML patches
 *     Load the XML tree to an TypeNode object tree
 *   Recursively calls fixup() on TypeNode tree to one time initialization and processing
 *   Calls resolve() on TypeNodes which haven't been resolved (can call multiple times, until all resolved or no more progress made)
 *   Calls verify() method recursively on TypeNode tree to verify all API items
 *
 *  writePackages - Write the each package and dub.json master package file
 *    Writes package for each repo
 *    Write toplevel dub.json package file
 */

enum DefsCmdPrefix = "//!"d; /// Prefix used for definition commands
enum DefsCommentPrefix = "//#"d; /// Prefix used for definition comments (not included in content)
enum DefaultGirPath = "/usr/share/gir-1.0"; /// Default path to search for GIR files

class Defs : Base
{
  this()
  {
  }

  /**
   * Load binding definition files
   * Params:
   *   paths = One or more paths to files or directories to load .d definition files from
   */
  void loadDefFiles(string[] defPaths)
  {
    this.defPaths = defPaths;
    loadDefPaths(defPaths);
  }

  /**
   * Load the definition files of an external dependency repository. Its repos are marked external, they are used for
   * type resolution, includes, and merges but are not written, and its global "//!info" values don't change the
   * info of this repo. Global rules (substitutions, reserved words, patches) apply to all repos as they do in the
   * dependency itself.
   * Params:
   *   dep = The dependency
   */
  void loadDependencyDefs(Dependency dep)
  {
    curDep = dep;
    scope(exit) curDep = null;

    loadDefPaths(dep.defPaths);

    if (dep.name.empty)
      dep.name = dep.dubInfo.get("name", [null])[0].to!string;

    if (dep.name.empty)
      throw new DependencyError("Dependency with defs '" ~ dep.defPaths.join(", ")
        ~ "' has no name, specify \"name\" or add a global //!info name to its defs");

    if (dependencies.canFind!(x => x.name == dep.name))
      throw new DependencyError("Duplicate dependency name '" ~ dep.name ~ "'");

    if (dep.root.empty)
      dep.root = dep.dubInfo.get("root", [dep.name.to!dstring])[0].to!string;

    dependencies ~= dep;
  }

  private void loadDefPaths(string[] defPaths)
  {
    string[] classFiles;

    foreach (path; defPaths)
    { // If path is a file load it as a single definition file, otherwise assume it is a directory and load all .d files it contains
      auto files = isFile(path) ? [path] : dirEntries(path, "*.d", SpanMode.shallow).map!(f => f.name).array.sort.array;

      foreach (filename; files)
      { // Process class files, which contain a dash in the filename, after the main repo files
        if (filename.baseName.canFind('-'))
          classFiles ~= filename;
        else
          loadDefs(filename);
      }
    }

    foreach (filename; classFiles)
      loadDefs(filename);
  }

  /**
   * Load a definition file. Filenames are of the form "namespaceV.d" and "namespaceV-glass.d",
   * such as "glib2.d" and "glib2-variant.d".
   *
   * Params:
   *   filename = The name of the definition file to load
   */
  void loadDefs(string filename)
  { // Curly brace block argument processing state machine
    enum BlockState
    {
      None, // Not processing a block
      Start, // Expecting opening brace '{'
      Content, // Processing content until '}'
    }

    // Definition code class state
    enum ClassState
    {
      Pre, // Pre class
      Start, // Start of class (expecting '{')
      In, // In class
      Post, // Post class
    }

    auto fileData = readText(filename).to!dstring; // The definition file data converted to a unicode dstring
    dstring[] cmdTokens; // Parsed definition command tokens (space separated and quoted strings)
    uint lineCount; // Current line count
    BlockState block; // Multi-line block processing state
    Repo curRepo; // Current repo or null
    dstring curModName; // Current module name or null
    ClassState classState; // Current definition code class state

    string posInfo()
    {
      return "(file '" ~ filename ~ "' line " ~ lineCount.to!string ~ ")";
    }

    // Process raw code lines in definition files (not definition commands)
    void processDefCode(dstring line, dstring lineRaw)
    {
      auto defCode = curRepo.modDefCode[curModName];

      if (classState == ClassState.Pre) // Not inside class?
      { // Is this a class declaration? Namespace modules have no class, so any class declarations are pre class code.
        // //!kind is stored by type name: the //!class name, or the module name when there is no //!class.
        auto typeName = !defCode.className.empty ? defCode.className : curModName;
        auto kind = typeName in curRepo.kindSubs;

        if ((!kind || *kind != TypeKind.Namespace) && (line.startsWith("class") || line.startsWith("abstract class")))
        {
          defCode.classDecl = line;
          classState = ClassState.Start;
        }
        else
          defCode.preClass ~= line; // Append to pre class content
      }
      else if (classState == ClassState.Start)
      {
        if (lineRaw == "{")
          classState = ClassState.In;
      }
      else if (classState == ClassState.In)
      {
        if (lineRaw == "}")
          classState = ClassState.Post;
        else
          defCode.inClass ~= line; // Append to inside class content
      }
      else
        defCode.postClass ~= line; // Append to inside class content
    }

    auto classSplitName = filename.baseName.stripExtension.split('-');
    auto pkgName = classSplitName[0];

    if (classSplitName.length > 1) // Is this a module definition file? Will have a dash separator between the package name and module name.
    {
      auto findRepo = repos.find!(x => x.dubPackageName.to!string == pkgName && x.dependency is curDep);
      if (findRepo.empty) // No match to package name?
        throw new Exception("Module definition file '" ~ filename ~ "' has no matching package '"
          ~ classSplitName[0] ~ "'");

      curRepo = findRepo.front; // Assign current package repository
      curModName = classSplitName[1].to!dstring;

      if (curModName !in curRepo.modDefCode) // If structure definition code wasn't already created, create it
        curRepo.modDefCode[curModName] = new DefCode;
    }

    foreach (line; fileData.splitLines) // Loop on definition file lines
    {
      lineCount++;
      auto lineStrip = line.strip;

      if (lineStrip.startsWith(DefsCommentPrefix)) // Skip definition comments
        continue;

      dstring cmdLine;

      if (lineStrip.startsWith(DefsCmdPrefix))
        cmdLine = lineStrip[DefsCmdPrefix.length .. $];

      if (!cmdLine)
      { // All lines which aren't definition commands get processed as potential code
        if (!curModName.empty)
          processDefCode(lineStrip, line);

        continue;
      }

      if (block == BlockState.Start) // Expecting block start?
      {
        if (cmdLine.startsWith('{'))
        {
          block = BlockState.Content;
          continue;
        }

        throw new Exception("'" ~ cmdTokens[0].to!string ~ "' command requires " ~ cmdTokens.length.to!string
          ~ " arguments " ~ posInfo);
      }

      if (block == BlockState.None)
      {
        if (cmdLine.empty) // Skip empty command lines
          continue;

        cmdTokens = cmdLine.splitQuoted.array; // Parse command tokens
      }
      else if (block == BlockState.Content) // Processing multi-line brace block content
      {
        if (!cmdLine.startsWith('}'))
        { // Append content to last command argument and advance to next line
          cmdTokens[$ - 1] ~= cmdLine ~ "\n";
          continue;
        }

        block = BlockState.None; // Closing brace of multi-line block argument, fall through to process the command
      }

      auto cmd = cmdTokens[0];
      auto findCmdInfo = defCommandInfo.find!(x => x.name == cmd);

      if (findCmdInfo.empty)
        throw new Exception("Unknown command '" ~ cmd.to!string ~ "' " ~ posInfo);

      auto cmdInfo = findCmdInfo[0];

      if ((cmdInfo.flags & DefCmdFlags.AllowBlock) && cmdTokens.length == cmdInfo.argCount) // Allow multi-line block arguments for some commands
      {
        block = BlockState.Start;
        cmdTokens ~= "";
        continue;
      }

      if (cmdInfo.flags & DefCmdFlags.VarArgs)
      {
        if (cmdTokens.length < cmdInfo.argCount + 1)
          throw new Exception("'" ~ cmd.to!string ~ "' command requires at least " ~ cmdInfo.argCount.to!string
            ~ (cmdInfo.argCount == 1 ? " argument " : " arguments ") ~ posInfo);
      }
      else if (cmdTokens.length != cmdInfo.argCount + 1)
        throw new Exception("'" ~ cmd.to!string ~ "' command requires " ~ cmdInfo.argCount.to!string
          ~ (cmdInfo.argCount == 1 ? " argument " : " arguments ") ~ posInfo);

      if (cmdInfo.flags & DefCmdFlags.ReqRepo && !curRepo)
        throw new Exception("'" ~ cmd.to!string ~ "' command requires 'repo' to be specified " ~ posInfo);

      if (cmdInfo.flags & DefCmdFlags.ReqClass && !curModName)
        throw new Exception("'" ~ cmd.to!string ~ "' command requires module to be specified " ~ posInfo);

      switch (cmd)
      {
        case "add", "del", "rename", "set":
          auto patch = new XmlPatch();

          try
          {
            final switch (cmd)
            {
              case "add":
                patch.parseAddCmd(cmdTokens[1], cmdTokens[2]);
                break;
              case "del":
                patch.parseDeleteCmd(cmdTokens[1]);
                break;
              case "rename":
                patch.parseRenameCmd(cmdTokens[1], cmdTokens[2]);
                break;
              case "set":
                patch.parseSetCmd(cmdTokens[1], cmdTokens[2]);
                break;
            }
          }
          catch (XmlPatchError e)
            throw new Exception("XML patch error: " ~ e.msg ~ " " ~ posInfo);

          patch.posInfo = posInfo;

          if (curRepo)
            curRepo.patches ~= patch;
          else
            patches ~= patch;
          break;
        case "class":
          if (cmdTokens.length > 3)
            throw new Exception("Too many arguments to 'class' command " ~ posInfo);

          if (classSplitName.length == 1) // Only update current module name if this is not a module definition file
            curModName = cmdTokens[1].snakeCase;

          if (cmdTokens.length > 2)
          {
            try
              classState = cmdTokens[2].capitalize.to!ClassState;
            catch (ConvException e)
              throw new Exception("Class command code location must be one of: "
                ~ [EnumMembers!ClassState].map!(x => x.to!string).join(", ") ~ " " ~ posInfo);
          }
          else
            classState = ClassState.In;

          if (curModName !in curRepo.modDefCode)
            curRepo.modDefCode[curModName] = new DefCode;

          curRepo.modDefCode[curModName].className = cmdTokens[1];
          break;
        case "gir":
          curRepo = new Repo(this, cmdTokens[1].to!string);
          curRepo.dependency = curDep;
          curRepo.defsFilename = filename;
          curRepo.dubPackageName = pkgName.to!dstring; // From definition filename
          repos ~= curRepo;
          curModName = null;
          break;
        case "info":
          if (curRepo)
            curRepo.dubInfo[cmdTokens[1].to!string] ~= cmdTokens[2];
          else if (curDep)
            curDep.dubInfo[cmdTokens[1].to!string] ~= cmdTokens[2];
          else
            dubInfo[cmdTokens[1].to!string] ~= cmdTokens[2];
          break;
        case "inhibit":
          try
            curRepo.modDefCode[curModName].inhibitFlags = cmdTokens[1 .. $].map!(x => x.capitalize.to!DefInhibitFlags)
              .fold!((a, b) => a | b);
          catch (ConvException e)
            throw new Exception("Invalid inhibit flags '" ~ cmdTokens[1 .. $].join(" ").to!string ~ "'");

          break;
        case "kind":
          TypeKind kind;

          try
            kind = cmdTokens[2].to!TypeKind;
          catch (Exception e)
            throw new Exception("Unknown type kind '" ~ cmdTokens[2].to!string ~ "' should be one of: " ~
              [EnumMembers!TypeKind].map!(x => x.to!string).join(", ") ~ " " ~ posInfo);

          curRepo.kindSubs[cmdTokens[1]] = kind;
          break;
        case "merge":
          curRepo.mergeNsVer = NamespaceVersion(cmdTokens[1], cmdTokens[2]);
          break;
        case "namespace":
          curRepo = new Repo(this, null);
          curRepo.defsFilename = filename;
          curRepo.dependency = curDep;
          curRepo.namespace = cmdTokens[1];
          curRepo.dubPackageName = pkgName.to!dstring; // From definition filename
          repos ~= curRepo;
          curModName = null;
          break;
        case "reserved":
          reservedWords[cmdTokens[1]] = true;
          break;
        case "subctype", "subdtype", "subtype":
          dstring[dstring]*[] subs;

          if (cmd == "subctype" || cmd == "subtype")
            subs ~= curRepo ? &curRepo.cTypeSubs : &cTypeSubs;

          if (cmd == "subdtype" || cmd == "subtype")
            subs ~= curRepo ? &curRepo.dTypeSubs : &dTypeSubs;

          foreach (subMap; subs)
          {
            if (cmdTokens[1] !in (*subMap))
              (*subMap)[cmdTokens[1]] = cmdTokens[2];
            else
              throw new Exception(cmd.to!string ~ " '" ~ cmdTokens[1].to!string ~ "' already exists " ~ posInfo);
          }
          break;
        default:
          assert(0);
      }
    }
  }

  /**
   * Load gir files specified in the loaded definition files to Repo objects.
   * Params:
   *   girPaths = Array of paths to search for Gir files
   * Returns: false if any XML patches failed to apply (errors are logged for all of them), true otherwise
   */
  bool loadRepos(string[] girPaths = [DefaultGirPath])
  {
    uint patchErrors;

    validateDependencies();

    repos = repos.sort!((x, y) => x.namespace < y.namespace).array;

    foreach (repo; repos)
    {
      if (repo.filename.empty)
        continue;

      auto searchPaths = repo.external ? repo.dependency.girPaths : girPaths;
      auto repoPaths = searchPaths.map!(path => buildPath(path, repo.filename ~ ".gir")).filter!(x => x.exists);

      if (repoPaths.empty)
        throw new Exception("Repository Gir file '" ~ repo.filename ~ "' not found (search paths = "
          ~ searchPaths.join(":") ~ ")" ~ (repo.external ? " for dependency '" ~ repo.dependency.name ~ "'" : ""));

      repo.filename = repoPaths.front;

      if (repoPaths.count > 1)
        warning("Multiple matches found for repository in path, using " ~ repo.filename);

      auto tree = new XmlTree();
      tree.parse(readText(repo.filename).toUTF32, repo.filename); // Load the Gir XML file

      XmlNode namespaceNode;

      if (tree.root)
      {
        foreach (n; tree.root.children)
          if (n.id == "namespace")
            namespaceNode = n;
      }

      if (!namespaceNode)
        throw new Exception("No 'namespace' XML node found in Gir file");

      foreach (patch; patches) // Apply global XML patches from defs file
      {
        try
          patch.apply(tree, namespaceNode);
        catch (XmlPatchError e)
        {
        }
      }

      foreach (patch; repo.patches) // Apply XML patches from defs file
      {
        try
          patch.apply(tree, namespaceNode);
        catch (XmlPatchError e)
        {
          error(e.msg ~ " " ~ patch.posInfo ~ " (Gir file '" ~ repo.filename ~ "')");
          patchErrors++;
        }
      }

      repo.fromXmlTree(tree); // Convert XML tree to Gir object tree
    }

    if (patchErrors > 0)
    {
      error(patchErrors.to!string ~ " definition XML patch " ~ (patchErrors == 1 ? "command" : "commands")
        ~ " failed to apply");
      return false;
    }

    fixupVerifyRepos();
    return true;
  }

  /// Check that the umbrella dub package of this repo is distinct from those of its dependencies
  private void validateDependencies()
  {
    if (dependencies.empty)
      return;

    auto name = dubInfo.get("name", [null])[0].to!string;

    if (name.empty)
      throw new DependencyError("A global //!info name is required in the defs when using dependencies");

    foreach (dep; dependencies)
      if (dep.name == name)
        throw new DependencyError("The package name '" ~ name ~ "' is also the name of a dependency, change the //!info name");
  }

  /**
   * Check the root D package names of the modules of this repo and its dependencies. The root of a repo is the first
   * component of the module names of its packages (`gid` in `gid.gtk4.widget`). Only the main giD repo, which has the
   * runtime (`gid.core`), GLib, and GObject modules which generated code of all repos imports, can use `gid`.
   */
  private void resolveRoot()
  {
    void check(string root, string what, bool runtime)
    {
      if (!validRoot(root))
        throw new DependencyError("Invalid root '" ~ root ~ "' of " ~ what ~ ", it must be a D identifier");

      if (runtime && root != GidRoot)
        throw new DependencyError("The root of " ~ what ~ " must be '" ~ GidRoot ~ "', since it contains the giD runtime");

      if (!runtime && root == GidRoot)
        throw new DependencyError("The root of " ~ what ~ " can't be '" ~ GidRoot ~ "', which is used by the main giD"
          ~ " repository, set a root with the //!info root defs command or the root gidgen.json key");
    }

    root = !rootOverride.empty ? rootOverride : dubInfo.get("root", [umbrellaName.to!dstring])[0].to!string;
    check(root, "this repo", repos.canFind!(x => !x.external && x.runtime));

    foreach (dep; dependencies)
    {
      check(dep.root, "dependency '" ~ dep.name ~ "'", repos.canFind!(x => x.dependency is dep && x.runtime));

      if (dep.root == root)
        throw new DependencyError("The root '" ~ root ~ "' is also the root of dependency '" ~ dep.name
          ~ "', change the root of one of them");
    }
  }

  /**
   * Decide which packages write unversioned shim modules (`gid.gtk.widget` importing `gid.gtk4.widget`). The latest
   * major of a library (highest GIR namespace version among packages that share the GIR namespace) writes one shim
   * per real module, unless the unversioned name would equal the versioned one, the repo is the giD runtime, or
   * shims are disabled for the repository.
   */
  private void resolveShims()
  {
    auto globalSetting = shimsOverride != ShimsSetting.Unset ? shimsOverride
      : parseShimsSetting(dubInfo.get("shims", null), "//!info shims");
    shimsEnabled = globalSetting != ShimsSetting.No;

    if (!shimsEnabled)
      return;

    Repo[][dstring] byLib;

    foreach (repo; repos.filter!(x => !x.external && !x.runtime))
      byLib[repo.namespace.toLower] ~= repo;

    foreach (lib, group; byLib)
    {
      Repo forced;
      Repo[] candidates;

      foreach (repo; group)
      {
        auto setting = parseShimsSetting(repo.dubInfo.get("shim", null),
          "//!info shim of package '" ~ repo.dubPackageName.to!string ~ "'");

        if (setting == ShimsSetting.Yes)
        {
          if (forced)
            throw new DependencyError("Both '" ~ forced.dubPackageName.to!string ~ "' and '"
              ~ repo.dubPackageName.to!string ~ "' set //!info shim yes for " ~ lib.to!string);

          forced = repo;
        }
        else if (setting != ShimsSetting.No)
          candidates ~= repo;
      }

      auto chosen = forced ? forced : latestRepo(candidates);

      if (!chosen)
        continue;

      if (chosen.namespace.toLower == chosen.dubPackageName) // Unversioned name would equal the versioned one
        continue;

      checkShimNamespace(chosen);
      chosen.writeShims = true;
    }
  }

  /**
   * The unversioned shim namespace `<root>.<namespace>` of `chosen` must not be `gid.core` or the versioned
   * namespace of another package in this repository (`<root>.<package>`).
   */
  private void checkShimNamespace(Repo chosen)
  {
    auto shimName = chosen.namespace.toLower;
    auto shimNs = root ~ "." ~ shimName.to!string;

    if (root == GidRoot && shimName == "core")
      throw new DependencyError("The unversioned shim namespace '" ~ shimNs ~ "' of package '"
        ~ chosen.dubPackageName.to!string ~ "' clashes with the giD runtime");

    foreach (repo; repos.filter!(x => !x.external && x !is chosen))
      if (repo.dubPackageName == shimName)
        throw new DependencyError("The unversioned shim namespace '" ~ shimNs ~ "' of package '"
          ~ chosen.dubPackageName.to!string ~ "' clashes with package '" ~ repo.dubPackageName.to!string ~ "'");
  }

  /// The package of a group with the highest GIR namespace version, or null if the group is empty
  private static Repo latestRepo(Repo[] group)
  {
    Repo best;

    foreach (repo; group)
      if (!best || cmpGirVersion(repo.nsVersion, best.nsVersion) > 0)
        best = repo;

    return best;
  }

  /// Ensure consistent state of repo data and fixup additional data (array parameter indexes, etc)
  private void fixupVerifyRepos()
  {
    foreach (repo; repos) // Duplicate namespaces would silently replace each other, which matters between a repo and its dependencies
    {
      auto nsVer = NamespaceVersion(repo.namespace, repo.nsVersion);

      if (auto prev = nsVer in repoHash)
        throw new DependencyError("Namespace " ~ nsVer.name.to!string ~ " version " ~ nsVer.version_.to!string
          ~ " is defined by both '" ~ prev.defsFilename ~ "' and '" ~ repo.defsFilename ~ "'");

      repoHash[nsVer] = repo;
    }

    foreach (repo; repos) // Resolve include and merge repos
    {
      foreach (inc; repo.includes)
      {
        if (auto incRepo = repoHash.get(inc, null))
          repo.includeRepos ~= incRepo;
        else
          throw new Exception("Unresolved dependency " ~ inc.name.to!string ~ " version " ~ inc.version_.to!string
            ~ " for package " ~ repo.dubPackageName.to!string);
      }

      if (repo.mergeNsVer.name)
      {
        repo.mergeRepo = repoHash.get(repo.mergeNsVer, null);
        if (!repo.mergeRepo)
          throw new Exception("Repo '" ~ repo.mergeNsVer.to!string ~ "' not found to merge '"
            ~ repo.dubPackageName.to!string ~ "' into");

        if (repo.mergeRepo.external != repo.external) // Merging would write into or from a package which is not written by this repo
          throw new DependencyError("Package '" ~ repo.dubPackageName.to!string ~ "' cannot be merged into '"
            ~ repo.mergeRepo.dubPackageName.to!string ~ "' of " ~ (repo.mergeRepo.external ? "a dependency" : "the main repo"));

        repo.mergeRepo.mergedRepos ~= repo;
      }
    }

    resolveRoot;

    foreach (repo; repos) // Fix-up repos
      repo.fixup;

    resolveShims;

    foreach (repo; repos.filter!(x => x.external)) // Packages of this repo must not replace those of a dependency
    {
      auto clash = repos.find!(x => !x.external && x.dubPackageName == repo.dubPackageName);

      if (!clash.empty)
        throw new DependencyError("Package '" ~ clash.front.dubPackageName.to!string ~ "' ('" ~ clash.front.defsFilename
          ~ "') has the same name as a package of dependency '" ~ repo.dependency.name ~ "'");
    }

    // Keep trying to resolve types until there are no more or no progress is made
    while (true)
    {
      auto count = unresolvedTypes.length;

      foreach (typeNode; unresolvedTypes.keys)
        typeNode.doResolve;

      if (count == unresolvedTypes.length)
        break;
    }

//    if (!unresolvedTypes.empty)
//      unresolvedTypes.keys.map!(x => x.fullName ~ ", " ~ x.dType ~ ", " ~ x.to!dstring ~ ", " ~ unresolvedTypes[x].to!uint.to!dstring).array.sort.join("\n").writeln;

    foreach (repo; repos)
      repo.verify;

    qualifyIfaceVfuncNames;
    logVirtualMethodSummary;
  }

  /**
   * Qualify the D names of interface vfunc methods with the interface name (vfuncGetName -> vfuncActionGetName) when
   * they collide with a class vfunc method or a vfunc method of another interface in a class implementing the
   * interface (directly or by an ancestor), or with a vfunc method of a prerequisite interface. Interface vfunc
   * methods are declared in the interface mixin templates, where identical names would hide or clash with the other
   * method. The qualified name is used for every class, since an interface mixin template is shared.
   */
  private void qualifyIfaceVfuncNames()
  {
    void qualifyCollisions(Func[] vfuncs)
    {
      Func[][dstring] byName;

      foreach (fn; vfuncs)
        byName[fn.dName] ~= fn;

      foreach (fns; byName.byValue)
        if (fns.length > 1)
          foreach (fn; fns)
            if ((cast(Structure)fn.parent).kind == TypeKind.Interface && !fn.vfuncQualified)
            {
              fn.vfuncQualified = true;
              infoWithLoc(__FILE__, __LINE__, fn.xmlLocation, "Qualifying interface virtual method name '"
                ~ fn.fullDName.to!string ~ "' which collides with another virtual method");
            }
    }

    foreach (repo; repos)
    {
      foreach (st; repo.structs)
      {
        if (st.active != Active.Enabled)
          continue;

        if (st.kind == TypeKind.Interface)
        {
          qualifyCollisions((st ~ st.allPrerequisiteIfaces).map!(x => x.activeVfuncs).join);
          continue;
        }

        if (st.kind != TypeKind.Object || !st.isGObjectDerived)
          continue;

        Func[] vfuncs;
        Structure[] ifaces;

        for (auto a = st; a; a = a.parentStruct)
        {
          vfuncs ~= a.activeVfuncs.filter!(fn => !vfuncs.canFind!(x => x.dName == fn.dName)).array; // Class vfunc overrides have the same name
          ifaces ~= a.allImplementStructs.filter!(x => !ifaces.canFind(x)).array;
        }

        qualifyCollisions(vfuncs ~ ifaces.map!(x => x.activeVfuncs).join);
      }
    }
  }

  /// Log a summary of generated and skipped virtual methods (info log level)
  private void logVirtualMethodSummary()
  {
    size_t generated, trampolines;
    size_t[string] skipped, noTrampoline;

    foreach (repo; repos)
      foreach (st; repo.structs)
        foreach (fn; st.functions)
          if (fn.funcType == FuncType.VirtualMethod)
          {
            if (st.active == Active.Enabled && fn.active == Active.Enabled)
            {
              generated++;

              if (fn.noTrampolineReason.empty)
                trampolines++;
              else // Group reasons by their message without parameter names and types
                noTrampoline[fn.noTrampolineReason.replaceAll(std.regex.regex(`'[^']*'`), "''")]++;
            }
            else
              skipped[st.active != Active.Enabled ? "class not active" : (fn.vfuncSkipReason.length > 0
                ? fn.vfuncSkipReason : fn.active.to!string.toLower)]++;
          }

    info("Virtual methods: " ~ generated.to!string ~ " generated, "
      ~ skipped.byValue.fold!((a, b) => a + b)(size_t(0)).to!string ~ " skipped"
      ~ (skipped.length > 0 ? " (" ~ skipped.keys.sort.map!(k => k ~ ": " ~ skipped[k].to!string).join(", ") ~ ")" : "")
      ~ ", " ~ trampolines.to!string ~ " with trampolines, " ~ noTrampoline.byValue.fold!((a, b) => a + b)(size_t(0))
      .to!string ~ " without" ~ (noTrampoline.length > 0 ? " (" ~ noTrampoline.keys.sort.map!(k => k ~ ": "
      ~ noTrampoline[k].to!string).join(", ") ~ ")" : ""));
  }

  /**
   * Write the packages for the loaded Repo objects defined in the definitions files.
   * Params:
   *   pkgPath = The path to the toplevel packages directory (should be absolute)
   *   subPkgPath = Sub-package path to write package libraries to (should be absolute and a subdirectory of pkgPath)
   */
  void writePackages(string pkgPath, string subPkgPath)
  {
    foreach (repo; repos.filter!(x => !x.external)) // External repos (dependencies) are not written
      repo.writePackage(subPkgPath);

    writeDubJsonFile(pkgPath, subPkgPath);
    writePackageReadme(pkgPath);
  }

  /**
   * Write master packages dub JSON file.
   * Params:
   *   pkgPath = The path to the toplevel packages directory (should be absolute)
   *   subPkgPath = Sub-package path to write package libraries to (should be absolute and a subdirectory of pkgPath)
   */
  private void writeDubJsonFile(string pkgPath, string subPkgPath)
  {
    auto relPath = relativePath(subPkgPath, pkgPath);

    string output = "{\n";

    foreach (key; ["name", "description", "copyright", "authors", "license", "homepage"])
    {
      if (auto val = dubInfo.get(key, null))
      {
        if (key == "authors")
          output ~= `  "authors": [` ~ val.map!(x => `"` ~ x.to!string ~ `"`).join(", ") ~ "],\n";
        else
          output ~= `  "` ~ key.to!string ~ `": "` ~ val[0].to!string ~ "\",\n";
      }
    }

    output ~= `  "targetType": "none",` ~ "\n";
	  output ~= `  "dependencies": {` ~ "\n";

    auto sortedRepos = repos.filter!(x => !x.mergeRepo && !x.external).map!(x => x.dubPackageName.to!string.toLower).array.sort;

    output ~= sortedRepos.map!(x => `    ":` ~ x ~ `": "*"`).join(",\n");
    output ~= "\n  },\n";

    output ~= `  "subPackages": [` ~ "\n";
    output ~= sortedRepos.map!(x => `    "` ~ buildPath(relPath, x).replace("\\", "/") ~ `/"`).join(",\n"); // Just use forward slashes on Windows
    output ~= "\n  ]\n}\n";

    auto path = buildPath(pkgPath, "dub.json");

    if (!path.exists || readText(path) != output) // Only update dub.json if changed (build optimization)
      write(path, output);
  }

  /// Write the top-level package README.md file
  private void writePackageReadme(string pkgPath)
  {
    auto s = "# " ~ ("name" in dubInfo ? (dubInfo["name"][0] ~ " - ") : "") ~ dubInfo["description"][0] ~ "\n\n";

    if (umbrellaName == "gid")
      s ~= "This is the top-level [Dub](https://dub.pm/) package for [giD](https://github.com/Kymorphia/gid) "
        ~ "the GObject Introspection D Language Binding Repository.\n\n";
    else
      s ~= "This is the top-level [Dub](https://dub.pm/) package for `" ~ umbrellaName.to!dstring ~ "`.\n\n";

    s ~= "Modules are named `" ~ root.to!dstring ~ ".<package>.<module>`";
    if (auto example = repos.filter!(x => !x.external && !x.runtime && !x.mergeRepo).frontIfNotEmpty(cast(Repo)null))
      s ~= ", for example `import " ~ root.to!dstring ~ "." ~ example.dubPackageName ~ ".types;`";
    s ~= ".\n";

    if (shimsEnabled)
    {
      s ~= "The latest major of a library also provides unversioned shims";
      if (auto shimEx = repos.filter!(x => x.writeShims).frontIfNotEmpty(cast(Repo)null))
        s ~= " such as `import " ~ root.to!dstring ~ "." ~ shimEx.namespace.toLower ~ ".types;`";
      s ~= ".\n";
    }

    s ~= "Applications should depend on the versioned subpackages they need";
    if (auto example = repos.filter!(x => !x.external && !x.runtime && !x.mergeRepo).frontIfNotEmpty(cast(Repo)null))
      s ~= " (`" ~ umbrellaName.to!dstring ~ ":" ~ example.dubPackageName ~ "`)";
    s ~= ", not the top-level `" ~ umbrellaName.to!dstring ~ "` package.\n";

    if (shimsEnabled)
      s ~= "If you rely on unversioned shim imports, use a dub constraint such as `\"~>1.0.0\"` "
        ~ "(`>=1.0.0 <1.1.0`). In dub, `~>1.0` means `>=1.0.0 <2.0.0`.\n";

    s ~= "\n";
    s ~= "## Sub Package Information\n\n";

    // Create a markdown table with info/links
    s ~= "| Library | Dub Package | D API | C API |\n| --- | --- | --- | --- |\n";

    auto umbrella = umbrellaName.to!dstring;

    s ~= repos.filter!(x => x.name != "gid" && !x.external).map!(r => format("| %-80s | %-80s | %-80s | %-80s |\n"d,
      "homepage" in r.dubInfo ? ("[" ~ r.namespace ~ " " ~ r.nsVersion ~ "](" ~ r.dubInfo["homepage"][0] ~ ")")
      : r.namespace ~ " " ~ r.nsVersion,
      "[" ~ umbrella ~ ":" ~ r.dubPackageName ~ "](https://code.dlang.org/packages/" ~ umbrella ~ "%3A" ~ r.dubPackageName ~ ")",
      "docs" in r.dubInfo ? ("[D API](" ~ r.dubInfo["docs"][0] ~ ")") : "",
      "capi" in r.dubInfo ? ("[C API](" ~ r.dubInfo["capi"][0] ~ ")") : "",
    )).join ~ "\n";

    s ~= "Consult the [giD README](https://github.com/Kymorphia/gid) for more information on programming with giD"
      ~ " and links to examples.\n";

    write(buildPath(pkgPath, "packages", "README.md"), s.to!string);
  }

  /**
   * Fix symbol name if it is a reserved word, by appending an underscore to it.
   * Params:
   *   name = The symbol name
   * Returns: The symbol name possibly with underscore appended if it is a reserved Dlang word
   */
  dstring symbolName(dstring name)
  {
    if (name in reservedWords) // Add underscore to reserved words
      return name ~ "_";
    else if (!name.empty && name[0] >= '0' && name[0] <= '9') // Starts with a digit? Can happen with some shortened enum members.
      return "_" ~ name;

    return name;
  }

  /**
   * Dump JSON representation of object tree for troubleshooting and debugging purposes.
   * Returns: JSONValue JSON object
   */
  JSONValue dumpJson(bool dumpDocs)
  {
    Base.dumpJsonDocs = dumpDocs;

    JSONValue js = JSONValue.emptyObject;
    js.jsonSetNonDefault("reservedWords", reservedWords.keys);
    js.jsonSetNonDefault("cTypeSubs", cTypeSubs);
    js.jsonSetNonDefault("dTypeSubs", dTypeSubs);
    js.jsonSetNonDefault("repos", repos);
    return js;
  }

  /// Dub umbrella package name of this repo
  @property string umbrellaName()
  {
    return dubInfo.get("name", ["gid"])[0].to!string;
  }

  string[] defPaths; /// Paths that definition files were loaded from
  string rootOverride; /// Root D package name from the config file, overrides the `//!info root` command
  string root; /// Root D package name of the modules of this repo (set when repos are loaded)
  ShimsSetting shimsOverride; /// `shims` key of the config file, overrides the global `//!info shims` command
  bool shimsEnabled; /// True if this repo writes unversioned shim modules (set when repos are loaded)
  bool[dstring] reservedWords; /// Reserved words (_ appended)
  dstring[dstring] cTypeSubs; /// Global C type substitutions
  dstring[dstring] dTypeSubs; /// Global D type substitutions
  dstring[][string] dubInfo; /// Package and repository info from `//!info` (name, description, copyright, authors, license, homepage, docs, capi, version, root, shim, shims); only "authors" uses multiple values, docs is a URL for D API docs used in generated README.md files only
  XmlPatch[] patches; /// Global XML patches specified in definitions file
  Repo[] repos; /// Gir repositories (including those of dependencies, which are marked external)
  Dependency[] dependencies; /// External dependency repositories
  private Dependency curDep; /// Dependency whose defs are being loaded or null for this repo
  Repo[NamespaceVersion] repoHash; /// Hash of repositories by namespace name and version
  TypeNode[dstring] cSymbolHash; /// Hash of all C symbols across all repos
  UnresolvedFlags[TypeNode] unresolvedTypes; /// TypeNode objects which have an unresolved type (for recursive type resolution)
}

/// Manual code from a definitions file
class DefCode
{
  DefInhibitFlags inhibitFlags; /// Module code generation inhibit flags
  dstring className; /// The class name
  dstring[] preClass; /// Pre class declaration code, line separated
  dstring classDecl; /// Class declaration
  dstring[] inClass; /// Code inside of the class, line separated
  dstring[] postClass; /// Post class code
}

/// Module code generation inhibit flags
enum DefInhibitFlags
{
  Nothing = 0, /// Don't inhibit anything
  Imports = 1 << 0, /// Inhibit automatic import code generation
  Init = 1 << 1, /// Inhibit class init code generation
  Funcs = 1 << 2, /// Inhibit function binding code generation
}

/// Definition command flags
enum DefCmdFlags
{
  AllowBlock = 1 << 0, /// Allow a multi-line block argument (last arg)
  ReqRepo = 1 << 1, /// Require repo to have been specified
  ReqClass = 1 << 2, /// Require struct to have been specified
  VarArgs = 1 << 3, /// Variable number of arguments, argCount is the minimum
  None = 0,
}

/// Definition command info
struct DefCmd
{
  dstring name;
  int argCount;
  BitFlags!DefCmdFlags flags;
  string help;
}

/// Exception for invalid external dependency repository configurations (reported by gidgen without a stack trace)
class DependencyError : Exception
{
  this(string msg, string file = __FILE__, size_t line = __LINE__)
  {
    super(msg, file, line);
  }
}

/// Whether unversioned shim modules are enabled, or whether a package provides them
enum ShimsSetting
{
  Unset, /// Not set, use the next source or the default (enabled)
  Yes, /// Enabled, or this package provides the shims of its library
  No, /// Disabled, or this package does not provide shims
}

/**
 * Parse a `//!info shim` or `//!info shims` value.
 * Params:
 *   vals = Info values, empty if the command was not given
 *   what = Description of the value for an error message
 * Returns: The setting, or `Unset` if `vals` is empty
 */
ShimsSetting parseShimsSetting(dstring[] vals, string what)
{
  if (vals.empty)
    return ShimsSetting.Unset;

  switch (vals[0].toLower)
  {
    case "yes", "true", "on":
      return ShimsSetting.Yes;
    case "no", "false", "off":
      return ShimsSetting.No;
    default:
      throw new DependencyError("Invalid " ~ what ~ " value '" ~ vals[0].to!string ~ "', expected yes or no");
  }
}

/**
 * Compare GIR namespace versions such as "4.0" and "2.91".
 * Returns: < 0 if `a` is older than `b`, 0 if they are equal, > 0 if `a` is newer
 */
int cmpGirVersion(dstring a, dstring b)
{
  auto ap = girVersionParts(a);
  auto bp = girVersionParts(b);
  auto n = max(ap.length, bp.length);

  foreach (i; 0 .. n)
  {
    auto av = i < ap.length ? ap[i] : 0;
    auto bv = i < bp.length ? bp[i] : 0;

    if (av != bv)
      return av > bv ? 1 : -1;
  }

  return 0;
}

private int[] girVersionParts(dstring ver)
{
  if (ver.empty)
    return [];

  try
    return ver.split('.').map!(p => p.empty ? 0 : p.to!int).array;
  catch (ConvException)
    throw new DependencyError("Invalid GIR version '" ~ ver.to!string ~ "'");
}

bool validRoot(string name)
{
  if (name.empty || (name[0] >= '0' && name[0] <= '9'))
    return false;

  foreach (c; name)
    if (c != '_' && !(c >= 'a' && c <= 'z') && !(c >= 'A' && c <= 'Z') && !(c >= '0' && c <= '9'))
      return false;

  return true;
}

/// External dependency repository (such as the main giD repository), loaded for type resolution only and not written
final class Dependency
{
  string name; /// Dub umbrella package name (from the configuration or the dependency defs "//!info name")
  string version_ = "*"; /// Dub version constraint used for dependencies on its packages
  string[] defPaths; /// Definition file or directory paths of the dependency
  string[] girPaths; /// GIR search paths of the dependency
  dstring[][string] dubInfo; /// Global dub info (//!info with no repo) of the dependency defs
  string root; /// Root D package name of the modules of the dependency (from the configuration, defs, or its name)
}

/// Display binding definition file help
void displayDefHelp()
{
  writeln("giD binding definition command help\n"
    ~ "Commands are prefixed with '//!'.\n"
    ~ "giD comments are prefixed with '//#' and aren't output to binding code.\n"
    ~ "Strings can be single or double quoted.\n"
    ~ "Some commands support multi-line values using opening and close braces within giD comment lines ('Block' flag).\n"
    ~ "Commands indicating 'Repo' in parenthesis require a repo to have been specified, 'Class' requires a class (or struct).\n"
    ~ "Commands:\n"
  );

  foreach (cmd; defCommandInfo)
  {
    auto flags = cast(int)cmd.flags;
    auto flagStr = flags != DefCmdFlags.None ? (" (" ~ 3.iota.filter!(x => (flags & (1 << x)))
      .map!(x => ["Block", "Repo", "Class"][x]).join(", ") ~ ")") : "";
    writeln(cmd.help ~ flagStr);
  }
}

// Command information
immutable DefCmd[] defCommandInfo = [
  {
    "add", 2, DefCmdFlags.AllowBlock, "add <XmlSelect> <AttributeValue | Xml> - Add an XML attribute or node"
  },
  {"class", 1, DefCmdFlags.ReqRepo | DefCmdFlags.VarArgs, "class <Class> [Pre|In|Post] - Current class/module and"
    ~ " location (defaults to In)"},
  {"del", 1, DefCmdFlags.None, "del <XmlSelect> - Delete an XML attribute or node"},
  {"gir", 1, DefCmdFlags.None, "gir <GirName> - GIR file to load"},
  {"info", 2, DefCmdFlags.None, "info <name> <value> - Set package or repository info. Package keys: name, description,"
    ~ " copyright, authors, license, homepage, docs, capi, version (multiple authors values can be given)."
    ~ " Repository keys: root (root D package name, global), shims (yes/no, global), shim (yes/no, per package:"
    ~ " whether this package provides the unversioned shims of its library)"},
  {"inhibit", 1, DefCmdFlags.ReqClass | DefCmdFlags.VarArgs, "inhibit [" ~ [EnumMembers!DefInhibitFlags]
    .map!(x => x.to!string.toLower).join(" ") ~ "] - Inhibit generation of certain module code (space separated flags)"},
  {"kind", 2, DefCmdFlags.ReqRepo, "kind <TypeName> <TypeKind> - Override a type kind"},
  {"merge", 2, DefCmdFlags.ReqRepo, "merge <Namespace> <Version> - Merge repo into the package with Namespace and Version"},
  {"namespace", 1, DefCmdFlags.None, "namespace <Namespace> - Create a repository from a namespace instead of a Gir file"},
  {
    "rename", 2, DefCmdFlags.None, "rename <XmlSelect> <AttributeName | XmlNodeId> - Rename an XML attribute or node ID"
  },
  {
    "reserved", 1, DefCmdFlags.None, "reserved <Word> - Identify a reserved word, an underscore will be appended to it"
  },
  {
    "set", 2, DefCmdFlags.AllowBlock, "set <XmlSelect> <AttributeValue | Xml> - Set an XML attribute or node"
  },
  {"subtype", 2, DefCmdFlags.None, "subtype <FromTypeName> <ToTypeName> - Substitute a type name (D and C types)"},
  {"subctype", 2, DefCmdFlags.None, "subctype <FromTypeName> <ToTypeName> - Substitute a C type name"},
  {"subdtype", 2, DefCmdFlags.None, "subdtype <FromTypeName> <ToTypeName> - Substitute a D type name"},
];
