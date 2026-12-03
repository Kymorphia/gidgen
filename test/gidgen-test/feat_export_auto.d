/// Export defaults and auto-export (DigExportFlags, DigSkip, DigObjectExportAll, @digNoExport): which members are
/// exported without attributes, D @property accessors as GObject properties, overloads and skipped members
module feat_export_auto;

import gid.glib2.c.functions;
import gid.glib2.c.types;
import gid.gobject2.c.functions;
import gid.gobject2.c.types;
import gid.gobject2.types : GTypeEnum;
import gid.gobject2.object : DigExportFlags, DigSkip, DigObjectExport, DigObjectExportAll, DigNamespace, ObjectWrap,
  gidDExceptionQuark, digMethod, digNoExport, digProperty, digSignal, digThrows, digVirtual;
import gid.gobject2.dig_method : _DExportKind, _dExportMethods, _dExportSkipped;
import std.string : fromStringz;
import std.typecons : No;

// Module defaults: methods (not functions or properties), GError for methods which can throw, skip silently
mixin DigNamespace!("GidgenAuto", "gidgen_auto", DigExportFlags.Methods | DigExportFlags.Throws, DigSkip.Silent);

/// A plain D interface: implementations are not exported as methods
interface AutoPlain
{
  int plainValue();
}

/// Uses the namespace defaults
class AutoNs : ObjectWrap, AutoPlain
{
  mixin DigObjectExport!(null, "Ns");

  int last;

  int sum(int a, int b) nothrow // gidgen_auto_ns_sum, no GError (nothrow)
  {
    return a + b;
  }

  void fail(string msg) // gidgen_auto_ns_fail(self, msg, error)
  {
    throw new Exception(msg);
  }

  @digThrows(false) int quiet() // No GError
  {
    return 4;
  }

  static int helper() // Not exported: no DigExportFlags.Functions
  {
    return 1;
  }

  @property int size() // Not exported: no DigExportFlags.Properties, and accessors are never methods
  {
    return 2;
  }

  void feed(int delegate() d) // Unsupported type: skipped silently (DigSkip.Silent)
  {
  }

  @digNoExport void hidden() // Excluded
  {
  }

  @digMethod("renamed") int explicit() nothrow // Explicit attribute: its own name (DigExportFlags.Throws applies too)
  {
    return 5;
  }

  int plainValue() // Interface implementation: not exported
  {
    return 6;
  }

  override string toString() // Override: not exported
  {
    return "AutoNs";
  }

  bool opEquals(int x) // Operator overload: not exported
  {
    return false;
  }

  void tmpl(T)(T x) // Template: not exported
  {
  }

  @digSignal void changed(int v) // Signal (emitChanged and connectChanged are generated): not a method
  {
  }

  @digVirtual protected int vfuncCompute(int x) // Vfunc: the invoker compute is exported as such, not as a method
  {
    return x + 1;
  }

  protected void prot() // Not public
  {
  }

  void _under() // Internal name
  {
  }
}

/// The class options replace the namespace defaults: functions and properties, warnings for skipped members
class AutoClass : ObjectWrap
{
  mixin DigObjectExport!(null, "Class", DigExportFlags.Functions | DigExportFlags.Properties, DigSkip.Warn);

  private int _count;
  private string _label = "lbl";
  private int _secret;
  private string[] _tags = ["t"];

  int method() // Not exported: no DigExportFlags.Methods
  {
    return 1;
  }

  static int twice(int x) // gidgen_auto_class_twice, no GError (no DigExportFlags.Throws)
  {
    return 2 * x;
  }

  @property int count() // Read-write property "count"
  {
    return _count;
  }

  @property void count(int v)
  {
    _count = v;
  }

  @property string label() // Read-only property "label"
  {
    return _label;
  }

  @property void secret(int v) // Write-only property "secret"
  {
    _secret = v;
  }

  @property string[] tags() // Read-write strv; the setter takes const(string)[]
  {
    return _tags;
  }

  @property void tags(const(string)[] v)
  {
    _tags = v.dup;
  }

  @digNoExport @property int hiddenProp() // Excluded
  {
    return 0;
  }

  @property int delegate() callback() // Unsupported property type: warning
  {
    return null;
  }

  @property static int staticProp() // Static: not a property
  {
    return 0;
  }

  @digProperty int explicitProp = 3; // Explicit attribute
}

/// DigObjectExportAll: methods, functions and properties (no Throws)
class AutoAll : ObjectWrap
{
  mixin DigObjectExportAll!(null, "All");

  private int _level = 7;

  int add(int a) // gidgen_auto_all_add
  {
    return _level + a;
  }

  static string greet(string who) // gidgen_auto_all_greet
  {
    return "hi " ~ who;
  }

  @property int level() // Property "level"
  {
    return _level;
  }

  @property void level(int v)
  {
    _level = v;
  }

  // Overloads: each with a distinct @digMethod name, or all but one @digNoExport
  @digMethod("scale_int") int scale(int x)
  {
    return x * 2;
  }

  @digMethod("scale_double") double scale(double x)
  {
    return x * 2;
  }

  int pick(int x)
  {
    return x;
  }

  @digNoExport int pick(string s)
  {
    return 0;
  }
}

// The exported functions as C code sees them
extern(C) nothrow
{
  int gidgen_auto_ns_sum(GObject* self, int a, int b);
  void gidgen_auto_ns_fail(GObject* self, const(char)* msg, GError** error);
  int gidgen_auto_ns_quiet(GObject* self);
  int gidgen_auto_ns_renamed(GObject* self);
  int gidgen_auto_ns_compute(GObject* self, int x);
  int gidgen_auto_class_twice(int x);
  GObject* gidgen_auto_all_new();
  int gidgen_auto_all_add(GObject* self, int a);
  char* gidgen_auto_all_greet(const(char)* who);
  int gidgen_auto_all_scale_int(GObject* self, int x);
  double gidgen_auto_all_scale_double(GObject* self, double x);
  int gidgen_auto_all_pick(GObject* self, int x);
}

private string[] exportedNames(T)()
{
  string[] names;
  foreach (m; _dExportMethods!T)
    names ~= m.name;
  return names;
}

/// Which members are exported
unittest
{
  import std.algorithm : sort;

  assert(exportedNames!AutoNs.sort.release == ["fail", "quiet", "renamed", "sum"]);
  assert(exportedNames!AutoClass == ["twice"]);
  assert(exportedNames!AutoAll.sort.release == ["add", "greet", "pick", "scale_double", "scale_int"]);

  foreach (m; _dExportMethods!AutoNs)
    assert(m.throws == (m.name == "fail"), m.name); // DigExportFlags.Throws: not nothrow, no @digThrows(false)

  foreach (m; _dExportMethods!AutoAll)
  {
    assert(!m.throws);
    assert(m.kind == (m.name == "greet" ? _DExportKind.Function : _DExportKind.Method));
  }
}

/// Calls through the exported functions
unittest
{
  auto ns = new AutoNs;
  auto self = cast(GObject*)ns._cPtr;
  GError* err;

  assert(gidgen_auto_ns_sum(self, 2, 3) == 5);
  gidgen_auto_ns_fail(self, "bad", &err);
  assert(err && err.domain == gidDExceptionQuark && err.message.fromStringz == "bad");
  g_clear_error(&err);
  assert(gidgen_auto_ns_quiet(self) == 4);
  assert(gidgen_auto_ns_renamed(self) == 5);
  assert(gidgen_auto_ns_compute(self, 1) == 2); // vfunc invoker

  assert(gidgen_auto_class_twice(4) == 8);

  auto all = gidgen_auto_all_new();
  assert(gidgen_auto_all_add(all, 1) == 8);
  auto s = gidgen_auto_all_greet("you");
  assert(s.fromStringz == "hi you");
  g_free(s);
  assert(gidgen_auto_all_scale_int(all, 3) == 6 && gidgen_auto_all_scale_double(all, 1.5) == 3.0);
  assert(gidgen_auto_all_pick(all, 9) == 9);
  g_object_unref(all);
}

private GParamSpec* findProperty(GObject* obj, string name)
{
  import std.string : toStringz;
  return g_object_class_find_property(cast(GObjectClass*)(cast(GTypeInstance*)obj).gClass, name.toStringz);
}

private extern(C) void countNotify(GObject* obj, GParamSpec* pspec, void* data)
{
  (*cast(int*)data)++;
}

/// D @property accessors as GObject properties (DigExportFlags.Properties)
unittest
{
  import gid.gobject2.types : ParamFlags;

  auto cls = new AutoClass;
  auto self = cast(GObject*)cls._cPtr;

  auto count = findProperty(self, "count");
  assert(count && (count.flags & ParamFlags.Readable) && (count.flags & ParamFlags.Writable));
  auto label = findProperty(self, "label");
  assert(label && (label.flags & ParamFlags.Readable) && !(label.flags & ParamFlags.Writable));
  auto secret = findProperty(self, "secret");
  assert(secret && !(secret.flags & ParamFlags.Readable) && (secret.flags & ParamFlags.Writable));
  assert(findProperty(self, "explicit-prop"));
  auto tags = findProperty(self, "tags");
  assert(tags && (tags.flags & ParamFlags.Readable) && (tags.flags & ParamFlags.Writable));
  assert(!findProperty(self, "hidden-prop") && !findProperty(self, "callback") && !findProperty(self, "static-prop"));
  assert(!findProperty(cast(GObject*)(new AutoNs)._cPtr, "size")); // No DigExportFlags.Properties

  // Same semantics as @digProperty on accessors: g_object_set calls the setter and notifies when the value changes
  int notified;
  g_signal_connect_data(self, "notify::count", cast(GCallback)&countNotify, &notified, null, cast(GConnectFlags)0);

  GValue val;
  g_value_init(&val, GTypeEnum.Int);
  g_value_set_int(&val, 5);
  g_object_set_property(self, "count", &val);
  assert(cls.count == 5 && notified == 1);
  g_object_set_property(self, "count", &val); // Same value: no notify
  assert(notified == 1);
  cls.count = 6; // The D setter doesn't notify
  assert(notified == 1);
  g_value_set_int(&val, 0);
  g_object_get_property(self, "count", &val);
  assert(g_value_get_int(&val) == 6);
  g_value_unset(&val);

  import gid.glib2.c.functions : g_strv_get_type, g_strfreev;
  import gid.gobject2.value : getVal, setVal;
  assert(cls.tags == ["t"]);
  GValue sval;
  g_value_init(&sval, g_strv_get_type());
  setVal(&sval, ["u", "v"]);
  g_object_set_property(self, "tags", &sval);
  assert(cls.tags == ["u", "v"]);
  g_object_get_property(self, "tags", &sval);
  assert(getVal!(string[])(&sval) == ["u", "v"]);
  g_value_unset(&sval);

  g_value_init(&val, GTypeEnum.String);
  g_object_get_property(self, "label", &val);
  assert(g_value_get_string(&val).fromStringz == "lbl");
  g_value_unset(&val);

  auto all = new AutoAll; // DigObjectExportAll includes properties
  assert(findProperty(cast(GObject*)all._cPtr, "level"));
}

/// DigSkip.Warn: skipped members are reported (printed with pragma(msg) when the module is compiled)
unittest
{
  static assert(_dExportSkipped!AutoClass == ["AutoClass.callback: not exported, unsupported property type"
    ~ " int delegate() (mark it @digNoExport to silence this)"]);
  static assert(_dExportSkipped!AutoNs.length == 1); // feed, skipped silently
}

/// Rules checked at compile time
unittest
{
  // Positive control
  static assert(__traits(compiles, {
    static class Good : ObjectWrap { mixin DigObjectExport!("GidgenAutoGood", "A", DigExportFlags.All); int f(int a) { return a; } }
  }));
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap
    {
      mixin DigObjectExport!("GidgenAutoBad", "A", DigExportFlags.Methods);
      void f(int a) {}
      void f(string s) {}
    }
  }), "Two auto-exported overloads");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap
    {
      mixin DigObjectExport!("GidgenAutoBad", "B", DigExportFlags.Methods);
      @digMethod("f_int") void f(int a) {}
      void f(string s) {}
    }
  }), "One overload without a @digMethod name");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap
    {
      mixin DigObjectExport!("GidgenAutoBad", "C", DigExportFlags.Methods, DigSkip.Error);
      void f(int a) {}
      void f(int delegate() d) {}
    }
  }), "Overloads are errors whatever the DigSkip mode, also with an unsupported overload");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "D", DigExportFlags.Methods, DigSkip.Error);
      void f(int delegate() d) {} }
  }), "DigSkip.Error");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "E", DigExportFlags.Properties, DigSkip.Error);
      @property int delegate() f() { return null; } }
  }), "DigSkip.Error for a property");
  static assert(__traits(compiles, {
    static class Good : ObjectWrap { mixin DigObjectExport!("GidgenAutoGood", "B", DigExportFlags.Methods, DigSkip.Error);
      @digNoExport void f(int delegate() d) {} }
  }), "@digNoExport silences DigSkip.Error");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "F", DigExportFlags.Methods, DigSkip.Silent);
      @digMethod void f(int delegate() d) {} }
  }), "Explicit attribute on an unsupported type stays an error");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "G", DigExportFlags.Methods); int getType() { return 0; } }
  }), "Auto-exported name collides with get_type");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "H"); @digMethod @digNoExport void f() {} }
  }), "@digNoExport with @digMethod");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "I", DigSkip.Warn, DigSkip.Error); }
  }), "Two DigSkip options");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "J", "x_get_type", "extra"); }
  }), "Too many strings");
  static assert(!__traits(compiles, {
    static class Bad : ObjectWrap { mixin DigObjectExport!("GidgenAutoBad", "K", 42); }
  }), "Unsupported option");
}
