module import_manager;

import code_writer;
import std_includes;
import utils;

import gir.structure;
import gir.type_node;

// Global import manager instance for use with beginImports/endImports
ImportManager importManager;

/**
  * Designate the start of output processing for module imports.
  * Params:
  *   klassModule = The klass or module being processed
  */
void beginImports(Structure klassModule)
{
  beginImports(klassModule.fullModuleName, klassModule.repo.packageNamespace);
}

/**
  * Designate the start of output processing for module imports.
  * Params:
  *   moduleName = The module name
  *   namespace = The default namespace (or null, the default)
  */
void beginImports(dstring moduleName, dstring namespace = null)
{
  assert(!importManager);
  importManager = new ImportManager(moduleName, namespace);
  importManager.add("gid.core.utils");
  importManager.add("types");
  importManager.add(namespace ~ ".c.functions");
  importManager.add(namespace ~ ".c.types");
}

/**
  * Indicates the end of processing for the current output module imports which was activated with beginImports().
  */
void endImports()
{
  assert(importManager);
  importManager = null;
}

/**
 * Add a module to the current ImportManager which was started with a call to `beginImports`.
 * Does nothing if there is no active ImportManager.
 * Params:
 *   mod = Full module name to add to imports
 */
void addImport(dstring mod)
{
  if (importManager)
    importManager.add(mod);
}

final class ImportManager
{
  this(dstring moduleName, dstring namespace = null)
  {
    this.classFullModuleName = moduleName;
    this.defaultNamespace = namespace;
  }

  /**
   * Add import module as a string with an optional symbol to an import symbols object.
   * Should only be used if there is no associated Structure object for the import.
   * Params:
   *   mod = The import module name (default namespace is used if not present)
   *   symbol = Optional symbol in the module to import
   */
  void add(dstring mod, dstring symbol = null)
  {
    if (symbol)
      add(mod, [symbol]);
    else
      add(mod, cast(dstring[])[]);
  }

  /**
   * Add import module as a string with symbols to an import symbols object. Should only be used if there is no associated Structure object for the import.
   * Params:
   *   mod = The import module name in the form namespace.module (if namespace is not supplied the supplied default is used)
   *   symbols = Array of symbols to add (empty to indicate all symbols wildcard)
   */
  void add(dstring mod, dstring[] symbols)
  {
    codeTrap("import.add", mod);

    if (!mod.canFind('.') && defaultNamespace)
      mod = defaultNamespace ~ "." ~ mod;

    if (classFullModuleName && mod == classFullModuleName) // Don't import self
      return;

    if (mod !in importHash) // Module name doesn't already exist?
      importHash[mod] = symbols.map!(x => tuple(x, true)).assocArray; // Add module and symbols (can be empty)
    else if (!importHash[mod].empty) // Module symbol array not wildcard?
    {
      if (!symbols.empty)
      {
        foreach (sym; symbols)
          importHash[mod][sym] = true; // Add symbol to symbol map
      }
      else
        importHash[mod].clear; // All symbols requested, empty the symbol array
    } // Module import is all symbols, doesn't matter if symbols were specified or not, will still be wildcard
  }

  /**
   * Remove an import module by string or import module symbol from an import object.
   * Params:
   *   mod = The import module name in the form namespace.module (if namespace is not supplied the supplied default is used)
   *   symbol = The symbol to remove or null (default) to remove all symbols
   * Returns: true if removed, false if no match was found
   */
  bool remove(dstring mod, dstring symbol = null)
  {
    if (!mod.canFind('.') && defaultNamespace)
      mod = defaultNamespace ~ "." ~ mod;

    if (mod !in importHash)
      return false;

    if (!symbol.empty)
    {
      if (symbol !in importHash[mod])
        return false;

      importHash[mod].remove(symbol);
      return true;
    }

    importHash.remove(mod);
    return true;
  }

  /**
   * Merge import symbols from another module symbol array.
   * Params:
   *   mergeSyms = Other module symbols to merge into this module symbol array
   */
  void merge(ImportManager mergeSyms)
  {
    foreach (s, syms; mergeSyms.importHash) // Add string imports from other ImportManager object
      add(s, syms.keys);
  }

  /**
   * Parse an import statement and add it to the import symbol array.
   * Params:
   *   statement = Import statement to parse
   */
  void parseImport(dstring statement)
  {
    auto tokens = statement.strip.stripRight(";").split;

    if (tokens.length >= 2 && tokens[0] == "import")
    {
      if (tokens.length > 3 && tokens[2] == ":")
        add(tokens[1], tokens[3 .. $].map!(x => x.strip(",")).array);
      else
        add(tokens[1]);
    }
    else
      throw new Exception("Invalid import statement '" ~ statement.to!string ~ "'");
  }

  /**
   * Generate the import commands for the import symbol object.
   * Params:
   *   prefix = A prefix to add to each import line (defaults to empty string)
   * Returns: Array of import statements
   */
  dstring[] generate(dstring prefix = null)
  { // Construct import statements which can be a module name or a module name with one or more symbols
    return importHash.byPair.map!(pair => prefix ~ "import " ~ pair.key ~ (pair.value ? (" : " ~ pair.value.keys
      .join(", ") ~ ";") : ";")).array.sort.array;
  }

  /**
   * Module names in this import set, sorted.
   * Returns: The imported module names
   */
  dstring[] modules()
  {
    return importHash.keys.sort.array;
  }

  /**
   * Write import statements to a code writer.
   * Params:
   *   writer = The code writer to write to
   *   prefix = A prefix to add to each import line (defaults to empty string)
   * Returns: true if any imports lines were written, false if empty
   */
  bool write(CodeWriter writer, dstring prefix = null)
  {
    auto importLines = generate(prefix);
    writer ~= importLines;
    return !importLines.empty;
  }

private:
  immutable dstring[] notClassMods = [".types", ".global", ".c.types", ".c.functions"]; // Modules which aren't class modules (matches end of module name)

  dstring classFullModuleName; /// The current class module name
  bool[dstring][dstring] importHash; /// moduleName => (Symbol => true)
  dstring defaultNamespace; /// Default namespace to use if not provided when adding imports
}

unittest
{
  // add with namespace: namespace prepended when module has no dot
  auto im = new ImportManager("Test.Module"d, "Gtk"d);
  im.add("Widget"d);
  assert(im.generate() == ["import Gtk.Widget;"d]);
}

unittest
{
  // add with full module: stored as-is when module contains dot
  auto im = new ImportManager("Test.Module"d);
  im.add("Gtk.Widget.Button"d);
  assert(im.generate() == ["import Gtk.Widget.Button;"d]);
}

unittest
{
  // add symbols: generate produces selective import statement
  auto im = new ImportManager("Test.Module"d, "Gtk"d);
  im.add("Widget"d, ["Button"d, "Label"d]);
  auto lines = im.generate();
  assert(lines.length == 1);
  assert(lines[0].canFind("Button") && lines[0].canFind("Label"));
  assert(lines[0].startsWith("import Gtk.Widget : "));
  assert(lines[0].endsWith(";"));
}

unittest
{
  // add wildcard: wildcard import first, then specific symbols, wildcard wins
  auto im = new ImportManager("Test.Module"d, "Gtk"d);
  im.add("Widget"d);
  im.add("Widget"d, "Button"d);
  assert(im.generate() == ["import Gtk.Widget;"d]);
}

unittest
{
  // remove module: add then remove, verify gone; remove non-existent returns false
  auto im = new ImportManager("Test.Module"d, "Gtk"d);
  im.add("Widget"d);
  assert(im.remove("Gtk.Widget"d) == true);
  assert(im.generate().empty);
  assert(im.remove("Gtk.NonExistent"d) == false);
}

unittest
{
  // remove symbol: add module with symbols, remove one, verify it's gone
  auto im = new ImportManager("Test.Module"d, "Gtk"d);
  im.add("Widget"d, ["Button"d, "Label"d]);
  assert(im.remove("Gtk.Widget"d, "Button"d) == true);
  assert(im.remove("Gtk.Widget"d, "Button"d) == false);
  auto lines = im.generate();
  assert(lines.length == 1);
  assert(lines[0].canFind("Label") && !lines[0].canFind("Button"));
}

unittest
{
  // merge: merge two ImportManagers, verify combined imports
  auto im1 = new ImportManager("Test.Module"d, "Gtk"d);
  im1.add("Widget"d, "Button"d);
  auto im2 = new ImportManager("Test.Module"d, "Gtk"d);
  im2.add("Window"d);
  im2.add("Widget"d, "Label"d);
  im1.merge(im2);
  auto lines = im1.generate();
  assert(lines.length == 2);
  // Widget has merged symbols from both
  auto widgetLine = lines[0].canFind("Widget") ? lines[0] : lines[1];
  assert(widgetLine.canFind("Button") && widgetLine.canFind("Label"));
  // Window is wildcard
  assert(lines[0].canFind("Window") || lines[1].canFind("Window"));
}

unittest
{
  // generate: produces sorted import statements with and without symbols
  auto im = new ImportManager("Test.Module"d);
  im.add("std.stdio"d, "writeln"d);
  im.add("std.conv"d);
  im.add("std.array"d, ["array"d, "appender"d]);
  auto lines = im.generate();
  assert(lines.length == 3);
  assert(lines[0].canFind("std.array"));
  assert(lines[1].canFind("std.conv"));
  assert(lines[2].canFind("std.stdio"));
}

unittest
{
  // parseImport: parse basic import statement
  auto im = new ImportManager("Test.Module"d);
  im.parseImport("import std.stdio;"d);
  assert(im.generate() == ["import std.stdio;"d]);
}

unittest
{
  // parseImport with selective: parse selective import statement
  auto im = new ImportManager("Test.Module"d);
  im.parseImport("import std.stdio : writeln, writef;"d);
  auto lines = im.generate();
  assert(lines.length == 1);
  assert(lines[0].canFind("writeln") && lines[0].canFind("writef"));
}

unittest
{
  // self-import prevention: adding own module is ignored
  auto im = new ImportManager("Gtk.Widget"d, "Gtk"d);
  im.add("Widget"d);
  assert(im.generate().empty);
}

unittest
{
  // invalid parseImport: exception thrown for invalid import statement
  auto im = new ImportManager("Test.Module"d);
  bool threw = false;
  try
    im.parseImport("not an import"d);
  catch (Exception e)
    threw = true;
  assert(threw);
}
