/// GIR export (digGirXml): classes, interfaces, constructors, methods, functions, virtual methods, properties, signals,
/// includes and annotations, checked in the XML and compiled with g-ir-compiler
module feat_export_gir;

import gid.glib2.variant : Variant;
import gid.gobject2.initially_unowned : InitiallyUnowned;
import gid.gobject2.object : DigExportFlags, DigGirInfo, DigInterfaceExport, DigObjectExport, DigNamespace, DigSubclass,
  ObjectWrap, digGirHeader, digGirXml, digConstructor, digMethod, digNullable, digProperty, digSignal, digThrows, digTransfer, digVirtual, GidOwnership;
import gid.gobject2.types : BindingFlags, ParamFlags, SignalFlags;
import std.algorithm : canFind;
import std.string : indexOf;

mixin DigNamespace!("GidgenGir", "gidgen_gir"); // No GIR version: DigGirInfo gives it

/// Exported interface
interface GirShape
{
  mixin DigInterfaceExport!(null, "Shape");

  @digVirtual int vfuncSides();
}

/// Exported interface extending another one
interface GirNamed : GirShape
{
  mixin DigInterfaceExport!(null, "Named");

  @digVirtual void vfuncRename(string name);

  @digProperty @property string caption();
  @digProperty @property void caption(string v);

  @digSignal void renamed(string name);
}

/// D-defined enum: base type in virtual methods
enum GirLevel : ubyte
{
  Low,
  High,
}

/// Exported class
class GirBase : ObjectWrap, GirNamed
{
  mixin DigObjectExport!(null, "Base");

  private string _caption = "n";
  @property string caption() { return _caption; }
  @property void caption(string v) { _caption = v; }

  @digProperty bool flag = true;
  @digProperty double ratio = 1.5;
  @digProperty float frac;
  @digProperty double amount;

  private double _scroll = 4;
  @digProperty @property double scroll() { return _scroll; }
  @property void scroll(double v) { _scroll = v; }
  @digProperty(ParamFlags.Readable | ParamFlags.Writable | ParamFlags.ConstructOnly) int fixed = -2;
  @digProperty string nothing;
  @digProperty string odd = "a<b>\"c\"&";
  @digProperty string[] tags = ["a", "b"];

  private int _ro = 4;
  @digProperty @property int readOnly() { return _ro; }

  @digSignal(SignalFlags.RunFirst | SignalFlags.NoRecurse | SignalFlags.NoHooks) bool changed(long v, GirBase other)
  {
    return false;
  }

  @digSignal(SignalFlags.RunCleanup) void cleaned() {}

  int vfuncSides() { return 4; }
  void vfuncRename(string name) {}

  @digVirtual protected double vfuncWeigh(GirLevel level, bool heavy, string label, ObjectWrap obj) { return 0; }

  this() { super(); }

  @digConstructor("with_ratio") this(double r)
  {
    super();
    ratio = r;
  }

  @digMethod @digNullable string maybe() { return null; }
  @digMethod @digTransfer(GidOwnership.None) GirBase self() { return this; }
  @digMethod void outs(out GirBase full, @digTransfer(GidOwnership.None) out GirBase none, ref int counter,
    out string[] list) {}
  @digMethod string[] strv(string[] input, @digNullable GirBase other) { return input; }
  @digMethod Variant variant(Variant v) { return v; }
  @digMethod BindingFlags flags(BindingFlags f) { return f; }
  @digMethod @digThrows void fail() {}
  @digMethod static ushort width(ubyte a, short b, ulong c, float d) { return 0; }
  @digMethod @digConstructor static GirBase create() { return new GirBase; }
}

/// Exported subclass, a GInitiallyUnowned and an abstract class
class GirChild : GirBase
{
  mixin DigObjectExport!(null, "Child");

  override protected double vfuncWeigh(GirLevel level, bool heavy, string label, ObjectWrap obj) { return 1; }
}

class GirFloating : InitiallyUnowned
{
  mixin DigObjectExport!(null, "Floating", DigExportFlags.Methods);

  int value() nothrow { return 1; }
}

abstract class GirAbstract : ObjectWrap
{
  mixin DigObjectExport!(null, "Abstract");
}

/// Not exported: DigSubclass only, or another namespace
class GirInternal : ObjectWrap
{
  mixin DigSubclass;
}

class GirOther : ObjectWrap
{
  mixin DigObjectExport!("GidgenGirOther", "Other");
}

/// Uses a type of another D namespace, which can't be described yet
class GirBad : ObjectWrap
{
  mixin DigObjectExport!("GidgenGirBad", "Bad");

  @digMethod GirOther other() { return null; }
}

private void checkHas(string xml, string[] parts...)
{
  foreach (p; parts)
    assert(xml.canFind(p), "Missing in GIR: " ~ p);
}

/// The XML of the types of the namespace
unittest
{
  auto xml = digGirXml!(DigGirInfo("GidgenGir", "libgidgen-gir.so", ["gidgen-gir.h"], ["gidgen-gir"], "1.0"),
    feat_export_gir);

  checkHas(xml, `<include name="GLib" version="2.0"/>`, `<include name="GObject" version="2.0"/>`,
    `<package name="gidgen-gir"/>`, `<c:include name="gidgen-gir.h"/>`,
    `<namespace name="GidgenGir" version="1.0" shared-library="libgidgen-gir.so" c:identifier-prefixes="GidgenGir"`
    ~ ` c:symbol-prefixes="gidgen_gir">`);

  // Only the DigObjectExport and DigInterfaceExport types of the namespace
  assert(!xml.canFind("Internal") && !xml.canFind("Other") && !xml.canFind("Bad"));

  // Interfaces
  checkHas(xml, `<interface name="Shape" c:symbol-prefix="shape" c:type="GidgenGirShape" glib:type-name="GidgenGirShape"`
    ~ ` glib:get-type="gidgen_gir_shape_get_type" glib:type-struct="ShapeInterface">`,
    `<interface name="Named"`, `<prerequisite name="Shape"/>`, `<virtual-method name="rename" invoker="rename">`,
    `<method name="sides" c:identifier="gidgen_gir_shape_sides">`,
    `<record name="NamedInterface" c:type="GidgenGirNamedInterface" glib:is-gtype-struct-for="Named">`,
    `<field name="g_iface"><type name="GObject.TypeInterface" c:type="GTypeInterface"/></field>`,
    `<property name="caption" writable="1" transfer-ownership="none"`,
    `<glib:signal name="renamed" when="last">`);

  // Classes, class structs, constructors
  checkHas(xml, `<class name="Base" c:symbol-prefix="base" c:type="GidgenGirBase" parent="GObject.Object"`
    ~ ` glib:type-name="GidgenGirBase" glib:get-type="gidgen_gir_base_get_type" glib:type-struct="BaseClass">`,
    `<implements name="Named"/>`, `<class name="Child" c:symbol-prefix="child" c:type="GidgenGirChild" parent="Base"`,
    `<field name="parent_class"><type name="BaseClass" c:type="GidgenGirBaseClass"/></field>`,
    `<field name="parent_instance" readable="0" private="1"><type name="Base" c:type="GidgenGirBase"/></field>`,
    `<constructor name="new" c:identifier="gidgen_gir_base_new">`,
    `<constructor name="new_with_ratio" c:identifier="gidgen_gir_base_new_with_ratio">`,
    `<constructor name="new_create" c:identifier="gidgen_gir_base_new_create">`,
    `<class name="Abstract" c:symbol-prefix="abstract" c:type="GidgenGirAbstract" parent="GObject.Object"`
    ~ ` glib:type-name="GidgenGirAbstract" glib:get-type="gidgen_gir_abstract_get_type"`
    ~ ` glib:type-struct="AbstractClass" abstract="1">`,
    `<field name="parent_class"><type name="GObject.InitiallyUnownedClass" c:type="GInitiallyUnownedClass"/></field>`,
    `<constructor name="new" c:identifier="gidgen_gir_floating_new">` ~ "\n"
    ~ `        <return-value transfer-ownership="none"><type name="Floating" c:type="GidgenGirFloating*"/>`,
    `<method name="value" c:identifier="gidgen_gir_floating_value">`);
  assert(!xml.canFind("gidgen_gir_abstract_new"));
  auto child = xml[xml.indexOf(`<class name="Child"`) .. $];
  child = child[0 .. child.indexOf("</class>")];
  assert(!child.canFind("<implements") && !child.canFind("<virtual-method")); // Not repeated, overrides aren't new

  // Virtual methods: slots in the class struct, D enums as their base type, strings and objects not owned
  checkHas(xml, `<virtual-method name="weigh" invoker="weigh">`, `<method name="weigh" c:identifier="gidgen_gir_base_weigh">`,
    `<field name="weigh">`, `<callback name="weigh">`,
    `<parameter name="self" transfer-ownership="none"><type name="Base" c:type="GidgenGirBase*"/></parameter>`,
    `<parameter name="level" transfer-ownership="none"><type name="guint8" c:type="guint8"/></parameter>`,
    `<parameter name="heavy" transfer-ownership="none"><type name="gboolean" c:type="gboolean"/></parameter>`,
    `<parameter name="obj" transfer-ownership="none"><type name="GObject.Object" c:type="GObject*"/></parameter>`);

  // Methods, functions and their annotations
  checkHas(xml, `<method name="maybe" c:identifier="gidgen_gir_base_maybe">` ~ "\n"
    ~ `        <return-value transfer-ownership="full" nullable="1"><type name="utf8" c:type="char*"/></return-value>`,
    `<return-value transfer-ownership="none"><type name="Base" c:type="GidgenGirBase*"/></return-value>`,
    `<parameter name="full" direction="out" caller-allocates="0" optional="1" transfer-ownership="full"><type`
    ~ ` name="Base" c:type="GidgenGirBase**"/></parameter>`,
    `<parameter name="none" direction="out" caller-allocates="0" optional="1" transfer-ownership="none">`,
    `<parameter name="counter" direction="inout" transfer-ownership="full"><type name="gint" c:type="gint*"/>`,
    `<array c:type="char***" zero-terminated="1"><type name="utf8" c:type="char*"/></array>`,
    `<parameter name="input" transfer-ownership="none"><array c:type="const char* const*" zero-terminated="1">`,
    `<parameter name="other" transfer-ownership="none" nullable="1">`,
    `<type name="GLib.Variant" c:type="GVariant*"/>`,
    `<parameter name="f" transfer-ownership="none"><type name="GObject.BindingFlags" c:type="GBindingFlags"/>`,
    `<method name="fail" c:identifier="gidgen_gir_base_fail" throws="1">`,
    `<function name="width" c:identifier="gidgen_gir_base_width">`,
    `<return-value transfer-ownership="none"><type name="guint16" c:type="guint16"/></return-value>`,
    `<type name="gint16" c:type="gint16"/>`, `<type name="guint64" c:type="guint64"/>`,
    `<type name="gfloat" c:type="gfloat"/>`);

  // Properties: flags and default values from the registered GParamSpecs
  checkHas(xml, `<property name="flag" writable="1" transfer-ownership="none" default-value="TRUE">`
    ~ `<type name="gboolean" c:type="gboolean"/></property>`,
    `<property name="ratio" writable="1" transfer-ownership="none" default-value="1.5">`,
    `<property name="frac" writable="1" transfer-ownership="none" default-value="0">`,
    `<property name="amount" writable="1" transfer-ownership="none" default-value="0">`,
    `<property name="scroll" writable="1" transfer-ownership="none" default-value="0">`,
    `<property name="fixed" writable="1" construct-only="1" transfer-ownership="none" default-value="-2">`,
    `<property name="nothing" writable="1" transfer-ownership="none"><type name="utf8"`,
    `<property name="odd" writable="1" transfer-ownership="none" default-value="a&lt;b&gt;&quot;c&quot;&amp;">`,
    `<property name="tags" writable="1" transfer-ownership="none">`
    ~ `<array zero-terminated="1" c:type="gchar**"><type name="utf8" c:type="gchar*"/></array></property>`,
    `<property name="read-only" transfer-ownership="none"`);

  // Signals: flags from g_signal_query
  checkHas(xml, `<glib:signal name="changed" when="first" no-recurse="1" no-hooks="1">`,
    `<parameter name="v" transfer-ownership="none"><type name="gint64" c:type="gint64"/></parameter>`,
    `<parameter name="other" transfer-ownership="none"><type name="Base" c:type="GidgenGirBase*"/></parameter>`,
    `<glib:signal name="cleaned" when="cleanup">`);
}

/// Auto-exported members, and a type of another namespace without a GIR version (problems are reported with an
/// exception)
unittest
{
  import feat_export_auto : AutoNs;
  import std.exception : collectExceptionMsg;

  auto xml = digGirXml!(DigGirInfo("GidgenAuto", "x.so", null, null, "1.0"), imported!"feat_export_auto");
  checkHas(xml, `<method name="fail" c:identifier="gidgen_auto_ns_fail" throws="1">`,
    `<function name="twice" c:identifier="gidgen_auto_class_twice">`,
    `<property name="count" writable="1" transfer-ownership="none"`, `<property name="label" transfer-ownership="none"`,
    `<property name="secret" readable="0" writable="1"`, `<constructor name="new" c:identifier="gidgen_auto_all_new">`);
  assert(!xml.canFind("plain_value") && !xml.canFind(`name="size"`));

  auto msg = collectExceptionMsg(digGirXml!(DigGirInfo("GidgenGirBad", "x.so", null, null, "1.0"), feat_export_gir));
  assert(msg.canFind("GirBad.other: type GirOther is in namespace GidgenGirOther, which has no GIR version"), msg);
}

/// g-ir-compiler accepts the GIR
unittest
{
  import std.file : mkdirRecurse, rmdirRecurse, tempDir, write;
  import std.path : buildPath;
  import std.process : execute;

  auto dir = buildPath(tempDir, "gidgen-test-gir");
  mkdirRecurse(dir);
  scope(exit) rmdirRecurse(dir);

  auto gir = buildPath(dir, "GidgenGir-1.0.gir");
  write(gir, digGirXml!(DigGirInfo("GidgenGir", "libgidgen-gir.so", null, null, "1.0"), feat_export_gir));
  auto res = execute(["g-ir-compiler", gir, "-o", buildPath(dir, "GidgenGir-1.0.typelib")]);
  assert(res.status == 0, res.output);

  gir = buildPath(dir, "GidgenAuto-1.0.gir");
  write(gir, digGirXml!(DigGirInfo("GidgenAuto", "x.so", null, null, "1.0"), imported!"feat_export_auto"));
  res = execute(["g-ir-compiler", gir, "-o", buildPath(dir, "GidgenAuto-1.0.typelib")]);
  assert(res.status == 0, res.output);
}

/// C header written with the GIR (digGirHeader): includes, type macros, structs and prototypes, compiled with gcc
unittest
{
  import std.array : split;
  import std.file : mkdirRecurse, rmdirRecurse, tempDir, write;
  import std.path : buildPath;
  import std.process : execute, executeShell;

  enum info = DigGirInfo("GidgenGir", "libgidgen-gir.so", null, null, "1.0");
  auto h = digGirHeader!(info, feat_export_gir);
  checkHas(h, "#ifndef GIDGEN_GIR_H\n", "#include <glib-object.h>\n", "G_BEGIN_DECLS\n",
    "typedef struct _GidgenGirBase GidgenGirBase;\n", "typedef struct _GidgenGirBaseClass GidgenGirBaseClass;\n",
    "typedef struct _GidgenGirShape GidgenGirShape;\n",
    "#define GIDGEN_GIR_TYPE_BASE (gidgen_gir_base_get_type ())\n",
    "#define GIDGEN_GIR_BASE(obj) (G_TYPE_CHECK_INSTANCE_CAST ((obj), GIDGEN_GIR_TYPE_BASE, GidgenGirBase))\n",
    "#define GIDGEN_GIR_IS_BASE(obj) (G_TYPE_CHECK_INSTANCE_TYPE ((obj), GIDGEN_GIR_TYPE_BASE))\n",
    "#define GIDGEN_GIR_BASE_GET_CLASS(obj) (G_TYPE_INSTANCE_GET_CLASS ((obj), GIDGEN_GIR_TYPE_BASE,"
    ~ " GidgenGirBaseClass))\n",
    "#define GIDGEN_GIR_SHAPE_GET_IFACE(obj) (G_TYPE_INSTANCE_GET_INTERFACE ((obj), GIDGEN_GIR_TYPE_SHAPE,"
    ~ " GidgenGirShapeInterface))\n",
    "struct _GidgenGirBase\n{\n  GObject parent_instance;\n};\n",
    "struct _GidgenGirChild\n{\n  GidgenGirBase parent_instance;\n};\n",
    "struct _GidgenGirShapeInterface\n{\n  GTypeInterface g_iface;\n",
    "struct _GidgenGirFloating\n{\n  GInitiallyUnowned parent_instance;\n};\n",
    "GType gidgen_gir_base_get_type (void) G_GNUC_CONST;\n",
    "GidgenGirBase *gidgen_gir_base_new_with_ratio (gdouble r);\n",
    "void gidgen_gir_base_fail (GidgenGirBase *self, GError **error);\n",
    "guint16 gidgen_gir_base_width (guint8 a, gint16 b, guint64 c, gfloat d);\n",
    "GVariant *gidgen_gir_base_variant (GidgenGirBase *self, GVariant *v);\n",
    "G_END_DECLS\n\n#endif /* GIDGEN_GIR_H */\n");

  // The parent struct is defined before the struct of its subclass
  assert(h.indexOf("struct _GidgenGirBase\n") < h.indexOf("struct _GidgenGirChild\n"));

  // The GIR lists the header; extra DigGirInfo.cIncludes entries are included too
  assert(digGirXml!(info, feat_export_gir).canFind(`<c:include name="gidgen_gir.h"/>`));
  auto xmlExtra = digGirXml!(DigGirInfo("GidgenGir", "x.so", ["extra.h"], null, "1.0"), feat_export_gir);
  assert(xmlExtra.canFind(`<c:include name="gidgen_gir.h"/>`) && xmlExtra.canFind(`<c:include name="extra.h"/>`));
  assert(digGirHeader!(DigGirInfo("GidgenGir", "x.so", ["extra.h"], null, "1.0"), feat_export_gir)
    .canFind("#ifndef GIDGEN_GIR_H\n#define GIDGEN_GIR_H\n\n#include <glib-object.h>\n#include <extra.h>\n"));

  // gcc accepts the header (with warnings as errors)
  auto dir = buildPath(tempDir, "gidgen-test-header");
  mkdirRecurse(dir);
  scope(exit) rmdirRecurse(dir);

  write(buildPath(dir, "gidgen_gir.h"), h);
  write(buildPath(dir, "gidgen_auto.h"), digGirHeader!(DigGirInfo("GidgenAuto", "x.so", null, null, "1.0"),
    imported!"feat_export_auto"));
  write(buildPath(dir, "test.c"), "#include <gidgen_gir.h>\n#include <gidgen_auto.h>\n");
  auto cflags = executeShell("pkg-config --cflags gobject-2.0");
  assert(cflags.status == 0, cflags.output);
  auto res = execute(["gcc", "-fsyntax-only", "-Wall", "-Werror", "-I" ~ dir] ~ cflags.output.split
    ~ buildPath(dir, "test.c"));
  assert(res.status == 0, res.output);
}
