/**
 * D shared library exporting GObject types with DigObjectExport, loaded by the C program export_test.c which has no D
 * main(): the D runtime is initialized by the library constructor of DigObjectExport and C threads are attached at C to
 * D entry points.
 */
module export_lib;

import core.atomic : atomicOp, atomicLoad;
import core.memory : GC;
import gid.core.utils : gidAttachThread;
import gid.gidgenfeat1.iface;
import gid.gidgenfeat1.iface_mixin; // Interface mixins are imported without selection
import gid.gidgenfeat1.object : FeatObject = ObjectWrap;
import gid.glib2.c.functions : g_main_context_iteration, g_quark_from_string;
import gid.glib2.error : ErrorWrap;
import gid.gobject2.initially_unowned : InitiallyUnowned;
import gid.gobject2.object : DigGirInfo, DigObjectExport, DigObjectExportAll, DigGirMain, DigNamespace,
  DigInterfaceExport, ObjectWrap, digConstructor, digMethod, digNullable, digThrows, digProperty, digNotifyAlways,
  digSignal, digVirtual;
import gid.gobject2.types : ParamFlags, SignalFlags;

// Namespace with its GIR version, needed by the GIR of export_mixer.d which uses these types
mixin DigNamespace!("GidgenExport", "1.0");

// The gir configuration builds a program which writes GidgenExport-1.0.gir (the version comes from DigNamespace)
version (DigGir) mixin DigGirMain!(DigGirInfo("GidgenExport", "libgidgen-export.so"), export_lib);

private shared int liveDObjects; // D objects of the exported types which were not finalized

/// GidgenExportObj, exported as gidgen_export_obj_get_type()
class ExportObj : FeatObject
{
  mixin DigObjectExport!("GidgenExport", "Obj");

  int initValue;
  @digProperty int count = 1;
  @digProperty string title = "hi";
  @digProperty(ParamFlags.Construct) int constructVal = 10;
  @digProperty @digNotifyAlways int noisy = 3;
  @digProperty int bumpTotal;

  @digSignal void bumped(int amount, string who)
  {
    bumpTotal = bumpTotal + amount;
  }

  @digSignal string greet(string name)
  {
    return "hello " ~ name;
  }

  @digSignal(SignalFlags.Detailed) void tagged(string text) {}

  @digSignal(SignalFlags.Action) void reset()
  {
    bumpTotal = 0;
  }

  this()
  {
    super();
    initValue = 77;
    liveDObjects.atomicOp!"+="(1);
  }

  ~this()
  {
    liveDObjects.atomicOp!"-="(1);
  }

  override protected void vfuncConstructed()
  {
    super.vfuncConstructed();
    setName(_cPtr !is null ? "constructed-bound" : "constructed-unbound");
  }

  override protected int vfuncCompute(int x)
  {
    return x * 3 + initValue;
  }

  override protected int vfuncGetId()
  {
    return 4242;
  }

  override protected bool vfuncLookup(int key, out int value)
  {
    if (key == 13)
      throw new ErrorWrap(g_quark_from_string("gidgen-export"), 13, "unlucky");

    return super.vfuncLookup(key, value); // Chain up to the C implementation of GidgenFeatObject
  }
}

/// GidgenExportChild, inherits the overrides of ExportObj
class ExportChild : ExportObj
{
  mixin DigObjectExport!("GidgenExport", "Child");

  override protected int vfuncCompute(int x)
  {
    return super.vfuncCompute(x) + 1000;
  }

  @digSignal void childEvent(int x) {}
}

/// GidgenExportShape, a GObject interface defined in D, exported as gidgen_export_shape_get_type() with the invokers
/// gidgen_export_shape_sides() and gidgen_export_shape_label()
interface ExportShape
{
  mixin DigInterfaceExport!("GidgenExport", "Shape");

  @digVirtual int vfuncSides();
  @digVirtual void vfuncLabel(string text);
}

/// Property and signal of a D interface; only ExportVirt implements it (C, Python, and GIR binding implementors of
/// Shape are left unchanged; binding-interface override_property is a follow-up)
interface ExportTagged
{
  mixin DigInterfaceExport!("GidgenExport", "Tagged");

  @digProperty @property string tag();
  @digProperty @property void tag(string v);

  @digSignal void tagChanged(string tag);
}

/// GidgenExportVirt, declares new virtual methods (the class struct of this type has two slots after GObjectClass)
class ExportVirt : ObjectWrap, ExportShape, ExportTagged
{
  mixin DigObjectExport!("GidgenExport", "Virt");

  private string _tag = "x";
  @property string tag() { return _tag; }
  @property void tag(string v) { _tag = v; }

  int vfuncSides()
  {
    return 4;
  }

  void vfuncLabel(string text)
  {
    title = "label " ~ text;
  }

  @digProperty string title = "hi";

  /// New virtual method
  @digVirtual protected int vfuncScale(int x)
  {
    return x * 2;
  }

  /// New virtual method with strings
  @digVirtual protected void vfuncJoin(string a, string b)
  {
    title = a ~ b;
  }

  this()
  {
    super();
  }

  /// gidgen_export_virt_new_with_title()
  @digConstructor("with_title") this(string t)
  {
    super();
    title = t;
  }

  /// Returns a new string, prefix can be NULL
  @digMethod string describe(@digNullable string prefix)
  {
    return (prefix is null ? "" : prefix ~ " ") ~ title;
  }

  /// GError with the domain of an ErrorWrap, or the D exception domain for other exceptions
  @digMethod @digThrows int divide(int a, int b)
  {
    if (b == 0)
      throw new ErrorWrap(g_quark_from_string("gidgen-export"), 3, "division by zero");

    if (b < 0)
      throw new Exception("negative divisor");

    return a / b;
  }

  /// Out parameters: transfer full for the string, array and object
  @digMethod void stats(string s, out int length, out string upper, out string[] chars, out ExportVirt same)
  {
    import std.uni : toUpper;

    length = cast(int)s.length;
    upper = s.toUpper;

    foreach (c; s)
      chars ~= [c];

    same = this;
  }

  /// Static method: plain C function
  @digMethod("abi_version") static int abiVersion()
  {
    return 3;
  }
}

/// GidgenExportVirtChild, overrides a new virtual method of its parent type
class ExportVirtChild : ExportVirt
{
  mixin DigObjectExport!("GidgenExport", "VirtChild");

  override protected int vfuncScale(int x)
  {
    return super.vfuncScale(x) + 1;
  }
}

/// GidgenExportFloating, a GInitiallyUnowned subclass (floating reference for C)
class ExportFloating : InitiallyUnowned
{
  mixin DigObjectExport!("GidgenExport", "Floating", "gidgen_export_floating_type");

  this()
  {
    super();
    liveDObjects.atomicOp!"+="(1);
  }

  ~this()
  {
    liveDObjects.atomicOp!"-="(1);
  }
}

/// GidgenExportAuto, exported without attributes: methods, static functions and @property accessors
class ExportAuto : ObjectWrap
{
  mixin DigObjectExportAll!("GidgenExport", "Auto");

  private int _level = 1;

  int add(int x) // gidgen_export_auto_add
  {
    return _level + x;
  }

  static int twice(int x) // gidgen_export_auto_twice
  {
    return 2 * x;
  }

  @property int level() // Property "level"
  {
    return _level;
  }

  @property void level(int v)
  {
    _level = v;
  }
}

/// Overwrite unused stack below the caller with zeros, so stale references aren't found by the conservative GC
pragma(inline, false)
private void clearStack() nothrow
{
  ubyte[16384] buf = 0;
  import core.volatile : volatileStore;
  volatileStore(&buf[0], 0);
}

/// Run D garbage collections and the default main context, so that unreferenced D objects are finalized and their
/// deferred final GObject unrefs run
export extern(C) void gidgen_export_collect() nothrow
{
  gidAttachThread();
  clearStack();

  foreach (i; 0 .. 4)
  {
    GC.collect;
    while (g_main_context_iteration(null, false)) {}
    clearStack();
  }
}

/// Returns: Number of live D objects of the exported types
export extern(C) int gidgen_export_live_dobjects() nothrow
{
  return liveDObjects.atomicLoad;
}

/// Emit the bumped signal from D (on a thread created by C)
export extern(C) void gidgen_export_emit_bumped(void* obj, int amount) nothrow
{
  gidAttachThread();

  try
  {
    if (auto o = cast(ExportObj)ObjectWrap._vfuncDObject(obj))
      o.emitBumped(amount, "D");
  }
  catch (Exception e)
    assert(0, e.msg);
}
