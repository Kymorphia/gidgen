# gidgen - GObject Instrospection D Binding Generator

**gidgen** is a GObject to D language (AKA Dlang) binding generator which is part of the **giD** project (pronounced as *giddy*).
The intention of this project is to create high quality D language bindings for libraries with GObject Introspection APIs.

The **gidgen** utility takes XML GObject Introspection Repository (GIR) files and generates D binding packages which can be used with [dub](https://dub.pm/).

The [giD Package Repository](https://github.com/Kymorphia/gid/) hosts the current archive of generated D bindings.
It currently includes bindings for Gtk4, Gtk3, GStreamer, libgda, WebKit, Vte terminal library, GtkSource code viewer widget, Apache Arrow, and more.

Please consult the documentation there for more information on developing D applications with giD library bindings.

The remainder of this document describes how to use **gidgen** for creating and improving D bindings.

## Features

Some of the features of **gidgen** include:

* The goal is to automatically generate quality bindings based on GIR API definitions, with minimal custom code.
* Cross platform support (Linux, MacOS, and Windows)
* Types:
  * Handles C callbacks with data "closures" using delegates and intelligent delegate lifecycle management.
  * Supports optional function/method parameters
  * Converts basic types between C and D code.
  * Converts between C zero terminated strings and D strings.
  * Support for GBoxed types.
  * Support for other complex memory managed referenced types, structures, and unions.
  * Arrays of any supported type.
  * Supports strv (`char**`) as `string[]` arrays.
  * Container types are converted between native D dynamic arrays (GArray, GByteArray, GPtrArray, GList, GSList).
  * GHashTable parameters and return values are converted between D associative arrays.
  * Support for getting and setting values of GValue and GVariant using templates and native D types.
  * Throws D exceptions for GErrors.
  * Native C library functions can be called directly if desired and are loaded dynamically at runtime.
* GObject:
  * Fluent object builder with construct-only properties support: `auto box = Box.builder.orientation(Orientation.Vertical).spacing(4).margin(10).cssName("container").build;`.
  * Wrapping of C GObject and Interface instances.
  * Uses interface proxy objects for interfaces when the GObject type is unknown to D.
  * GObject properties are provided as getter/setter D `@property` methods.
  * Each GObject signal has delegate and function callback type aliases and a `connectSignalName()` template.
  * Support for signal "detail" parameters like property names used with the GObject "notify" property.
  * Method aliases are automatically generated for class or interface methods which conflict with ancestor classes.
* Binding Package Definitions:
  * Binding package definition files are just D source code files with additional commands added as specially formatted comments,
    making it easier to edit custom binding D code.
  * Issues with GIR API repository files are corrected using commands in the definition files to patch the XML data,
    providing a simple yet powerful way to fix issues with API definitions and a clean separation with custom binding code.
* Binding Packages:
  * Generates binding package dub.json files.
  * Supports multiple versions of packages and can use the same top-level module name (gtk3 vs gtk4 for example which are both `gtk`),
    though they cannot be used simultaneously in the same application.
  * Outputs detailed warnings for GIR API elements which have issues or are not currently supported.
  * Command line options for identifying and resolving GIR issues.
  * Support for debugging gidgen using traps in gdb, to set breakpoints when specific parts of the binding are processed.
* Binding coverage reports:
  * A differentiation is made between API which is explicitly disabled with a def rule because it is not currently supported (Disabled),
    API which is automatically disabled by gidgen because of gidgen limitations/GIR issues (Unsupported), and API which is not wanted in the binding (Ignored).
    Ignored items aren't included in the coverage statistics and are either not useful for the binding or are replaced by custom code.
  * The report can be customized to output items of different types and their Active state.
* API documentation
  * Converts Gtk-Doc documentation to DDoc for use with [dejadoc](https://codeberg.org/ddn/dejadoc)

## Command Line Argument Reference

Command line help reference is produced with the `--help` command argument:

```sh
./gidgen --help
GObject Introspection Dlang binding generator
-d           --defs Add a path to a directory of binding definition files or a single file (default: defs/)
-g       --gir-path Add a path to search for GIR files (default: gir/ if present, otherwise /usr/share/gir-1.0)
-p       --pkg-path Top-level package binding output path (default: .)
-s    --subpkg-path Subpackage path to write individual library packages to (default: packages/)
          --config Read options from a JSON config file (defaults to gidgen.json in the current directory if present)
         --def-help Display binding definition file command help
        --log-level Log level (all, trace, info, warning, error, critical, fatal, off)
     --log-gir-locs Log GIR file locations in warnings
    --log-code-locs Log code locations in warnings
           --report Output binding coverage statistics (defaults to --report-options AllUncovered)
      --report-file File to output report to (defaults to stdout if not specified)
   --report-options Customize report output (logically OR'd flags with '|' character, 'help' for flag list)
          --suggest Output definition file command suggestions
   --dump-selectors Dump XML selectors for warnings
      --dump-ctypes Dump all raw C types
      --dump-dtypes Dump all raw D types
       --dump-kinds Dump the list of type kinds
     --dump-matches Dump XML patch selector matches
       --dump-traps Dump code trap actions
             --trap Add gdb breakpoint 'action:regex', action: domain (help to list), regex: pattern to match
-h           --help This help information.
```

### Basic Commands

These are basic commands which are used for general use cases.

* **-d, --defs**: Add a path to a directory of giD binding definition files or a single file. Can be specified multiple times.
  Defaults to **defs/** if that directory exists.
* **-g, --gir-path**: Add a path to the GIR search path. Can be specified multiple times.
  Defaults to **gir/** if that directory exists, otherwise **/usr/share/gir-1.0**.
* **-p, --pkg-path**: Top-level package binding output path. Defaults to the current directory (**.**).
* **-s, --subpkg-path**: Subpackage path to write individual library packages to. Defaults to **packages/**.
* **--log-level**: Set the output log level. Can be one of: all, trace, info, warning, error, critical, fatal, or off.
  The default value is **warning**. A value of **info** can be used to display useful information about automatic binding decisions,
  which are potentially problematic.
* **--config**: Read options from a JSON config file. If this option is given, the file must exist.
  If it is omitted, **gidgen.json** in the current directory is used when that file exists.

### Configuration File

Options can be stored in a **gidgen.json** file so that a repo can be generated with `gidgen` and few or no flags.
Command line flags override the config file, and the config file overrides the path defaults described above.

Relative paths in the config are resolved relative to the configuration file's directory, so `gidgen --config path/to/gidgen.json`
works even if it is not run from that directory. The following keys are supported (path keys that correspond to repeatable
flags accept a string or an array of strings):

* **defs**, **gir-path**, **pkg-path**, **subpkg-path**
* **report**, **report-file**, **report-options**
* **log-level**, **log-gir-locs**, **log-code-locs**, **suggest**
* **root**: Root D package name of the modules of the repository, see [Module Names](#module-names)
* **shims**: Whether to write unversioned shim modules, see [Unversioned Shim Modules](#unversioned-shim-modules)
  (boolean, default `true`, overrides the global `//!info shims` command)

An unknown key is an error. The **dependencies** key is described below.

### Module Names

Modules of a binding package are named `<root>.<dubPackageName>.<module>`, for example `gid.gtk4.widget`, `gid.gtk4.c.types`,
`gid.gobject2.object`, and `gid.glib2.variant`, where the dub package name includes the library major version (`gtk4`, `gtk3`).
The module files are written to `packages/<dubPackageName>/<root>/<dubPackageName>/`, and the `dub.json` of each package has
`importPaths` of `["."]` and `sourcePaths` of `["<root>"]`. The giD runtime modules are `gid.core.utils`, `gid.core.loader`,
`gid.core.basictypes`, `gid.core.wrap`, `gid.core.types`, and `gid.core.global`, plus `gid.core.c.types` and
`gid.core.c.functions` (they have no version, and are written to the glib2 package).
`import gid.core;` publicly imports the D-facing runtime modules (not the `c.*` modules).

The *root* is configured per repository, in the config file with the **root** key or with the global `//!info root` defs
command (the config file takes precedence). It defaults to the dub top-level package name (global `//!info name`).
A dependency repository root is the **root** key of its `dependencies` entry, else its `//!info root`, else its name.
The root `gid` is reserved for the main giD repository, which contains the runtime (`gid.core`), GLib, and GObject modules
which the generated code of all repositories imports, so any other repository must use a different root (for example
`gid_apache`, with module names like `gid_apache.arrow23.table`). It must be a valid D identifier and be different from the
roots of its dependencies. Generated code of all repositories refers to the runtime, GLib, and GObject modules with the
`gid` root.

### Unversioned Shim Modules

The package of the latest major version of a library also contains unversioned shim modules, one per real module,
named `<root>.<library>.<module>` where *library* is the GIR namespace in lowercase. For example `gid.gtk.widget` is:

```d
/// Unversioned import of the latest major version of this module, [gid.gtk4.widget]
module gid.gtk.widget;
public import gid.gtk4.widget;
```

The same is done for `c.types`, `c.functions`, mixins, interface proxies, and merged namespaces (`gid.gobject.object`
imports `gid.gobject2.object`, `gid.glib.variant` imports `gid.glib2.variant`). The shim files are written next to the
versioned modules in the same package (`packages/gtk4/gid/gtk/widget.d`), not as a separate dub subpackage, and are
included in `sourcePaths` so they are compiled (they have ModuleInfo). `gid:gtk3` has no shims.

The latest major is the highest GIR namespace version among packages of that library in the repository. A package can
override this with `//!info shim yes` (this package provides the shims for its library) or `//!info shim no` (this
package does not). A shim is not written when the unversioned name would be the same as the versioned one
(`freetype2`, `libxml2`). The giD runtime (`gid.core`) has no shims.

Shims can be disabled for the whole repository with `"shims": false` in gidgen.json or the global `//!info shims no`
command (the config file takes precedence; values `yes`/`true`/`on` and `no`/`false`/`off` are accepted in defs).
External repositories such as **gid_apache** use their own root and typically disable shims:

```json
{
  "root": "gid_apache",
  "shims": false,
  "dependencies": [
    { "name": "gid", "defs": "gid/defs", "gir": "gid/gir", "version": "~>0.9.15", "root": "gid" }
  ]
}
```

The equivalent defs commands are `//!info root gid_apache` and `//!info shims no` (the config file overrides them).

A new library major, which changes what an unversioned import points to, should only be added in a minor version bump
of the binding repository. Users who rely on unversioned shim imports should use a dub constraint such as
`"gid:gtk4": "~>1.0.0"` (`>=1.0.0 <1.1.0`). In dub, `~>1.0` means `>=1.0.0 <2.0.0` and would include a later 1.x that
might change the default major. Versioned modules of two majors can be linked together; only one major of a library can be
used per process.

Each generated `c/functions.d` module lists the shared libraries of its package and registers them with the runtime in its
`shared static this()` (`gidResolveLibs(LIBS, "gid.gtk4", "Gtk")`). A small marker module (`gid.gtk4.c._gidlib_Gtk`) is
also generated, so the loader can see every linked package and its GIR namespace in `ModuleInfo` before any library is
opened, regardless of static constructor order. Libraries are opened with `RTLD_GLOBAL` by default. If another major of
the same library is also linked, both are opened with `RTLD_LOCAL` instead, so they do not collide. The
`GID_RTLD_LOCAL` and `GID_RTLD_GLOBAL` environment variables override this per package. Packages are recorded by
name, which `isLibAvailable` of `gid.core` uses to report whether the library of a package was loaded.
When several linked packages define a class for the same GType name, the runtime picks the one matching the GType instance
and the requested D type, without calling any `get_type` function of the other packages.

### External Dependency Repositories

A binding repository can depend on the packages of another giD repository, for example a **gid_apache** repository of the
Apache Arrow and Parquet bindings which uses the glib2, gio2, etc. packages of the main giD repository instead of
containing them. The **dependencies** key in the config file lists the other repositories:

```json
{
  "dependencies": [
    { "name": "gid", "defs": "gid/defs", "gir": "gid/gir", "version": "~>0.9.15" }
  ]
}
```

* **name**: Dub package name of the dependency's top-level package. Optional, defaults to the global `//!info name` of its defs.
* **defs**: Definition file or directory path (string or array of strings). Required.
* **gir**: Directory to search for the GIR files of the dependency (string or array of strings). Required.
* **version**: Dub version constraint used in package dependencies (defaults to `*`).
* **root**: Root D package name of the modules of the dependency, used in imports of its modules. Optional, defaults to the
  global `//!info root` of its defs, else its name.

Relative paths are resolved relative to the config file's directory.

The definition files and GIRs of the dependency are loaded so that types, GIR includes, and `//!merge` commands resolve
exactly as they do in the dependency repository, but its packages are *external*:
they are not written, are not listed in the top-level dub.json, are left out of the README.md and the `--report`, and package dependencies on them are written
as `"gid:glib2": "~>0.9.15"` (dependency name and version) rather than with the name of the repository being generated.
The packages of the repository itself keep its own top-level name (for example `"gid_apache:arrow19"`).

Notes and restrictions:

* The repository's defs need a global `//!info name` (and description, etc.) which is different from the dependency names.
  The global `//!info` values of the dependency are not used for the repository.
* Global rules in the dependency defs (reserved words, type substitutions, XML patches) apply to the whole run, so the repository's defs
  should only add rules for its own packages.
* The dependency defs must not define a namespace or package name which the repository also defines (this is an error),
  nor may a package of one be merged into a package of the other.
* All defs of the dependency and the GIRs they name are loaded, even those which the repository does not use.
* The dependencies are only configurable in the config file, there is no command line form.

```json
{
  "defs": "defs",
  "gir-path": "gir",
  "pkg-path": ".",
  "subpkg-path": "packages",
  "report": true,
  "report-file": "report.txt"
}
```

### Report Commands

A binding coverage report can be created and is configurable with the following options:

* **--report** Generate a coverage report
* **--report-file** Specify a file to write the report to. Uses stdout by default if not specified.
* **--report-options** Can be used to customize the report output.
  Consists of one or more flags which are logically OR'd with the '|' pipe character.
  The default is **AllUncovered** if not specified.

#### Report Options

The available report options can be output by specifying **--report-options help** which will display:

```sh
./gidgen --report-options help
Report options help (values can be logically OR'd with '|'):
Summary        Generate a binding coverage summary table
Enabled        Show Enabled item names
Disabled       Show Disabled item names
Ignored        Show Ignored item names
Unsupported    Show Unsupported item names
Structs        Show Structure/Class names
Funcs          Show Function/Method names
Signals        Show Signal names
Fields         Show Field names
All            Generate a full report
AllEnabled     Generate a report of all Enabled items
AllDisabled    Generate a report of all Disabled items
AllIgnored     Generate a report of all Ignored items
AllUnsupported Generate a report of all Unsupported items
AllUncovered   Generate a report of all Disabled and Unsupported items (default)
```

The **Summary** flag outputs a table of coverage statistics, described in more detail below.

There are four flags which determine the active state of items whose names will be output:

* **Enabled** Displays names of items which are enabled and present in the generated binding.
* **Disabled** Displays names of items which are explicitly disabled with a def rule because they are not currently supported (no warning is generated).
* **Ignored** Displays names of items which are intentionally ignored and not considered to be relevant to D bindings (not useful, redundant, or replaced by custom code).
* **Unsupported** Displays names of items which are automatically disabled because of a limitation in gidgen or an issue with the GIR specification (a warning is generated).

Four of the flags determine the types of items whose names will be output:

* **Structs** Structured data, including: structs, classes, interfaces, and unions. Correspond to a single module in the binding package.
* **Funcs** Functions including: global functions, static class functions, and methods.
* **Signals** GObject signals.
* **Fields** Structure fields, which includes: structs, classes, and unions.

The remaining flags are for convenience and are combinations of the previous flags, including:

* **All** All of the above flags, which creates a full report.
* **AllEnabled** All four of the item type flags and the Enabled flag, which outputs the names of all enabled items which are output in the binding.
* **AllDisabled** All four of the item type flags and the Disabled flag, which outputs the names of all of the explicitly disabled items.
* **AllIgnored** All four of the item type flags and the Ignored flag, which outputs the names of all of the ignored items.
* **AllUnsupported** All four of the item type flags and the Unsupported flag, which outputs the names of all of the unsupported API items which are not covered.
  These count against the total coverage scores.
* **AllUncovered** All four of the item type flags and the Disabled and Unsupported flags, which outputs the names of all API items which are not covered,
  whether explicitly disabled or automatically marked as unsupported. This is the default.

#### Summary

Example summary output:
```sh
[Summary]
Package    |       Structs        |        Funcs         |       Signals        |        Fields        |
           |  Act  Dis  Uns  Perc |  Act  Dis  Uns  Perc |  Act  Dis  Uns  Perc |  Act  Dis  Uns  Perc |
GLib       |   86    8    0   100 | 1358  623   10  99.3 |    0    0    0   100 |  213   23   35  85.9 |
GModule    |    3    0    0   100 |    8    6    0   100 |    0    0    0   100 |    0    0    0   100 |
GObject    |   64    2    0   100 |  306  158    3  99.0 |    3    0    0   100 |  231    8   10  95.9 |
Gdk        |   80    0    0   100 |  478   34    5  99.0 |   33    0    2  94.3 |   32    0    1  97.0 |
GdkPixbuf  |   16    0    0   100 |   95   12    2  97.9 |    4    0    0   100 |   42    4    2  95.5 |
Gid        |    3    0    0   100 |    0    0    0   100 |    0    0    0   100 |    0    0    0   100 |
Gio        |  374    2    0   100 | 1729  162   17  99.0 |   80    0    1  98.8 |  885  195   32  96.5 |
Graphene   |   21    0    0   100 |  367   43    0   100 |    0    0    0   100 |   40    0    0   100 |
Gsk        |   57    0    0   100 |  266   24    4  98.5 |    0    0    0   100 |   13    0    2  86.7 |
Gtk        |  542    0    0   100 | 3593  115   10  99.7 |  342    1    3  99.1 |  601   95    9  98.5 |
HarfBuzz   |   35    0    0   100 |  407   52   42  90.6 |    0    0    0   100 |   71   28   11  86.6 |
Pango      |   54    0    0   100 |  388   44   12  97.0 |    0    0    0   100 |  162   11    8  95.3 |
PangoCairo |    4    0    0   100 |   26    5    0   100 |    0    0    0   100 |    0    0    0   100 |
cairo      |   20    0    1  95.2 |  327   56    3  99.1 |    0    0    0   100 |   38    0    1  97.4 |
freetype2  |    5    0    0   100 |    0    0    0   100 |    0    0    0   100 |    0    0    0   100 |
```

The **Package** column contains the package name. Additional columns are shown for the enabled item types (Structs, Funcs, Signals, Fields).
Each of the additional columns contains sub columns for the number of Active (Act), Disabled (Dis), and Unsupported (Uns) items.
The final sub-column contains the percentage coverage, which is the count of Active items from the total Active, Disabled, and Unsupported items.
Ignored items are not included in the coverage percentage calculation as they are not considered to be a part of the API binding.

### Binding Debugging Commands

The following commands are useful for improving and troubleshooting bindings.

* **--def-help** Display giD binding definition file help.
* **--log-gir-locs** Log GIR file locations in warnings. This is useful for locating API definitions in GIR files which have issues.
* **--suggest** Outputs automated suggestions of XML patch commands which might be applicable. They should be reviewed for correctness.
* **--dump-selectors** Dumps `set` command XML selectors for GIR warnings as a convenient start point for defining XML patches.
* **--dump-ctypes** Display all C types from all packages.
* **--dump-dtypes** Display all D types from all packages and their designated type kinds.
* **--dump-kinds** Display the list of type kinds which are used for classifying types for binding generation.
  Type kinds: Unknown, Basic, String, BasicAlias, Enum, Flags, Callback, Container, Simple, Pointer, Opaque, Wrap, Boxed, Reffed, Object, Interface, Namespace
* **--dump-matches** Dumps XML selector matches. Useful for troubleshooting XML patch commands in package definition files.

### gidgen Program Debugging Commands

These commands are useful for debugging the gidgen CLI program itself and pausing execution in GDB at specific points of binding processing.

* **--log-code-locs** Log code locations in warnings. Useful for locating the source code which resulted in a particular warning (can be sorted to group similar issues).
* **--dump-traps** Dump all binding generation traps, which GDB breakpoints can be set on.
* **--trap REGEX** Add a binding generation trap matching REGEX, which will cause a GDB debugger breakpoint.

## Binding Definition File Reference

Binding definition files are just D language files with a .d extension, but which can contain special giD command comments.
These files control various aspects of binding generation and can also contain custom D binding code.

There are 3 scopes of binding definition files, defined below:
* **global.d** - This specially named file defines global commands which are relevant to all binding libraries.
* **packageVER.d** - There is usually one file per library with the name of the package, which is used for commands and global binding code for the library.
  For example: `glib2.d`.
* **packageVER-module_name.d** - Files for modules of a library can also be defined and these take the name of the package
  and snake_case name of the class/structure separated by a dash.
  These files contain commands and custom code related to the specific class or structure. These are primarily used for organization purposes,
  since commands and custom code for classes/structs can also be defined in the library definition file as well using the `class` command.
  For example: `gobject2-value.d`

### Command Syntax

* Commands are prefixed with `//!`.
* giD comments are prefixed with `//#` and aren't output to binding code.
* Strings can be single or double quoted.
* Some commands support multi-line values using opening and close braces within giD comment lines (seldom used).

### Command Reference

Binding definition file command reference can be output with the `--def-help` command line option.
This outputs the following:

```sh
./gidgen --def-help
giD binding definition command help
Commands are prefixed with '//!'.
giD comments are prefixed with '//#' and aren't output to binding code.
Strings can be single or double quoted.
Some commands support multi-line values using opening and close braces within giD comment lines ('Block' flag).
Commands indicating 'Repo' in parenthesis require a repo to have been specified, 'Class' requires a class (or struct).
Commands:

add <XmlSelect> <AttributeValue | Xml> - Add an XML attribute or node (Block)
class <Class> [Pre|In|Post] - Current class/module and location (defaults to In) (Repo)
del <XmlSelect> - Delete an XML attribute or node
gir <GirName> - GIR file to load
info <name> <value> - Set package info (name, description, copyright, authors, license, homepage, docs, capi),
multiple authors values can be given
inhibit [nothing imports init funcs] - Inhibit generation of certain module code (space separated flags) (Class)
kind <TypeName> <TypeKind> - Override a type kind (Repo)
merge <Namespace> <Version> - Merge repo into the package with Namespace and Version (Repo)
namespace <Namespace> - Create a repository from a namespace instead of a Gir file
rename <XmlSelect> <AttributeName | XmlNodeId> - Rename an XML attribute or node ID
reserved <Word> - Identify a reserved word, an underscore will be appended to it
set <XmlSelect> <AttributeValue | Xml> - Set an XML attribute or node (Block)
subtype <FromTypeName> <ToTypeName> - Substitute a type name (D and C types)
subctype <FromTypeName> <ToTypeName> - Substitute a C type name
subdtype <FromTypeName> <ToTypeName> - Substitute a D type name
```
These commands are described in more detail in the following sections.

### GIR XML Patching Commands

There are often issues with GIR XML API definition files.
To correct such issues the XML data can be patched using `add`, `del`, `rename`, or `set` commands.
Sometimes these commands are also used for customizing behavior of the resulting bindings.

These commands use an XML selector to find a single XML element/attribute or match multiple ones using wildcards.

#### Gidgen GIR Extensions

Gidgen supports a number of extensions which are used for additional configuration of the resulting bindings.

The following XML attributes can be specified on API items and are set to a value of 1 to enable them:
* **disable** - Disable an API item, which should be addressed through gidgen improvements or custom binding code.
* **ignore** - Also disables an API item, but is used for marking APIs as not useful for D bindings.
* **unsupported** - API item as unsupported. These are identified candidates for future gidgen improvements.
  Not normally specified directly, but utilized by gidgen when an unsupported API item is detected.

**Additional features:**

* A method or function return value can be an output array parameter length, by specifying `length="-1"` in the XML attributes for the array.
* Input array parameters can be used as the length of an output array parameter or return value,
  by setting the `length` XML attribute of the array to the relevant parameter index (subtract 1 if there is a instance parameter).

#### XML selector reference

* Provides a way of selecting one or more nodes or attributes
* Node IDs are separated by periods: `repository.namespace`
* Node selectors default to using `repository.namespace` as the root, to cut down on redundancy
* "name" attributes can be matched in square brackets: `function[my_function]`
* Other attribute values can be matched with ATTR=VAL syntax: `function[c:identifier=g_boxed_copy]`
* Multiple attributes can be matched (logic AND) by seperating them with commas: `function[my_function,version=1.22]`
* When selecting an attribute it follows surrounded by a second set of square brackets: `record[my_struct][opaque]`
* If the selected node does not have any attribute selection criteria it can be empty brackets: `namespace[][name]`
* Wildcards:
  * Selectors select a single node/attribute unless wildcards are used
  * To match a node anywhere in the XML doc use '*' as the first node ID component: `*.array[ByteArray]`
  * A wildcard node selector is specified by prepending a '*' before the node ID: `function[my_function].*parameter`
  * A wildcard attribute selector is followed by square brackets to specify the attribute: `record[my_record].*parameter[introspectable]`
  * Wildcards can be specified in attribute values by including them in the value: `function[new*]`

#### Command Reference

Additional details on the XML patching commands are below:

* **add** - For adding XML elements. The selector defines the node or nodes under which to add the XML,
  which is defined as the second parameter. For example: `//!add repository '<include name="GLib" version="2.0"/>'`
* **del** - For deleting XML elements or attributes. The selector defines the node(s) or attribute(s) to delete.
  For example: `//!del '*class[glib:get-type=intern][glib:get-type]'` which deletes all attributes named **glib:get-type**
  that are defined within an element named **class** that has the value **intern**.
* **rename** - Rename XML elements. For example: `//!rename record[Variant] class` would rename the **record** element
  with the name **Variant** to be a **class** instead of a **record**.
* **set** - Set the value of XML elements or attributes. For example: `//!set record[IOChannel][opaque] 1`
  is used for setting IOChannel to be opaque.

### Binding Scope Commands

Some commands are used for defining the current scope of other commands.
These include: `gir`, `namespace`, and `class`.

The `gir` command is used for processing a GIR XML file to create bindings from.
It is usually the first command in a library definition file and instructs gidgen to process a GIR file and create bindings for it.
It takes a single argument which is the GIR filename without the **.gir** extension.
For example: `//!gir Gtk-4.0`

The `namespace` command is used instead of the `gir` command to define a new namespace.
This can be used for defining a custom library/namespace which is not represented by a GIR file.
One example is the Gid namespace which is used for binding support code and is declared like: `//!namespace Gid`.

The `class` command can be used following either a `gir` or `namespace` command and selects the current class or structure which other commands act upon.
This can be specified multiple times in top-level package definition files to select the active class to modify.
The second parameter is optional and can be one of Pre, In, or Post.
This specifies the current location to insert code into, either before, inside, or after the module class and defaults to In.

### Binding Behavior Commands

There are several commands which modify the behavior of binding generation. These are described in more detail below:
* **info** - Used for defining values in dub.json package files. It takes a name, which is one of:
  name, description, copyright, authors, license, homepage, docs, or capi.
  The **docs** and **capi** values define URLs to the package D and C API reference respectively, and are only used in generated package README.md files.
  The second parameter is the value to assign. The **authors** info value can be assigned multiple times, to be used when there are multiple authors.
  Example: `//!info description "GObject introspection D binding repository"`
* **inhibit** - This command is used to inhibit automatic code generation for modules and takes one or more space separated values from:
  imports, init, or funcs. These values inhibit code generation for imports, class init methods, and methods/functions respectively.
* **kind** - Override the **kind** of a type. gidgen automatically determines what kind a type is (Basic, String, Object, etc).
  This command takes a type identifier followed by the kind label, which can be obtained from executing `./gidgen --dump-kinds`.
  For example: `//!kind OptionEntry Simple`
* **merge** - This causes the current repo to be merged with another named repo identified by it's namespace and version.
  The giD Package Repository distribution use this for merging GLib, GObject, and Gid into a single library to resolve mutual dependency issues.
  For example: `//!merge GLib 2.0`
* **reserved** - Identify a reserved word, which will cause any instances of it in binding symbols to have an underscore appended to it.
  This is primarily used for identifying all D language reserved words. For example: `//!reserved version`.
* **subtype** - Used for renaming (substituting) a type name. This command applies for both D and C types.
  Example: `//!subtype "unsigned char" ubyte`.
* **subctype** - This command is used for renaming C types only. For example: `//!subctype GObject ObjectC`.
* **subdtype** - Used for renaming D types only. For example `//!subdtype Object WrapObject`.

## What about GtkD and gir-to-d?

The author of this project made an effort to get [GtkD](https://gtkd.org/) and [gir-to-d](https://github.com/gtkd-developers/gir-to-d/tree/master)
to generate a more complete GTK4 binding.
However, after much work it was decided that efforts would be better spent to create a new GObject Introspection binding utility for this purpose.
This project is the result of that effort.
