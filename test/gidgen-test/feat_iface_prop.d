/// Properties and signals on D interfaces (DigInterface)
module feat_iface_prop;

import gid.glib2.c.functions : g_free;
import gid.gobject2.c.functions;
import gid.gobject2.c.types;
import gid.gobject2.object : DigExportFlags, DigInterface, DigObjectExport, DigSubclass, ObjectWrap, digProperty,
  digSignal;
import gid.gobject2.types : ParamFlags, SignalFlags;
import std.string : fromStringz, toStringz;
import std.typecons : Yes;

/// Prerequisite interface with a property
interface IfaceIdentified
{
  mixin DigInterface!"GidgenTestIfaceIdentified";

  @digProperty @property int id();
  @digProperty @property void id(int v);
}

/// Interface with properties and signals
interface IfaceNamed : IfaceIdentified
{
  mixin DigInterface!"GidgenTestIfaceNamed";

  @digProperty @property string title();
  @digProperty @property void title(string v);

  @digProperty @property int hidden(); // Read-only

  @digSignal void renamed(string oldName, string newName);
  @digSignal bool handleRename(string name);
  @digSignal(SignalFlags.Detailed) void tagged(string text);
}

extern(C) void onTitleNotify(GObject* obj, GParamSpec* pspec, void* data) nothrow
{
  (*cast(int*)data)++;
}

class IfaceLabel : ObjectWrap, IfaceNamed
{
  mixin DigSubclass!"GidgenTestIfaceLabel";

  private int _id;
  private string _title;
  private int _hidden = 7;

  @property int id() { return _id; }
  @property void id(int v) { _id = v; }

  @property string title() { return _title; }
  @property void title(string v) { _title = v; }

  @property int hidden() { return _hidden; }
}

class IfaceLabelChild : IfaceLabel
{
  mixin DigSubclass!"GidgenTestIfaceLabelChild";

  override @property string title() { return "child-" ~ super.title; }
  override @property void title(string v) { super.title = v; }
}

/// Class of the interface: get/set, notify, emit/connect, a prerequisite property, a subclass
unittest
{
  auto o = new IfaceLabel;
  IfaceNamed n = o;
  auto gobj = cast(GObject*)o._cPtr;

  assert(n.id == 0 && n.title is null && n.hidden == 7);

  char* str;
  int id, hidden;
  g_object_get(gobj, "id", &id, "title".toStringz, &str, "hidden".toStringz, &hidden, null);
  assert(id == 0 && hidden == 7 && str is null);

  int notifies;
  g_signal_connect_data(gobj, "notify::title", cast(GCallback)&onTitleNotify, &notifies, null, GConnectFlags.Default);

  g_object_set(gobj, "title", "hello".toStringz, "id".toStringz, 3, null);
  assert(n.title == "hello" && n.id == 3 && notifies == 1);

  g_object_set(gobj, "title", "hello".toStringz, null); // Unchanged: no notify
  assert(notifies == 1);

  g_object_get(gobj, "title", &str, "id".toStringz, &id, null);
  assert(id == 3 && str.fromStringz == "hello");
  g_free(str);

  n.title = "x"; // Direct setter does not notify (same as class properties)
  assert(n.title == "x" && notifies == 1);

  string[] seen;
  n.connectRenamed((string oldName, string newName) { seen ~= oldName ~ ">" ~ newName; });
  n.emitRenamed("a", "b");
  assert(seen == ["a>b"]);
  n.connectRenamed((string oldName, string newName, IfaceNamed self) {
    assert(self is n);
    seen ~= "self";
  });
  n.emitRenamed("c", "d");
  assert(seen == ["a>b", "c>d", "self"]);

  bool handled;
  n.connectHandleRename((string name) { handled = name == "ok"; return handled; });
  assert(n.emitHandleRename("ok") && handled);
  handled = false;
  assert(!n.emitHandleRename("no") && !handled);

  int tags;
  n.connectTagged("blue", (string text) { tags++; });
  n.emitTagged("blue", "x");
  n.emitTagged("red", "y");
  assert(tags == 1);

  auto c = new IfaceLabelChild;
  IfaceNamed cn = c;
  auto cg = cast(GObject*)c._cPtr;
  g_object_set(cg, "title", "z".toStringz, null);
  assert(cn.title == "child-z");
  char* cstr;
  g_object_get(cg, "title", &cstr, null);
  assert(cstr.fromStringz == "child-z");
  g_free(cstr);
}

/// A class with its own property plus an interface construct property
interface IfaceLevel
{
  mixin DigInterface!"GidgenTestIfaceLevel";

  @digProperty(ParamFlags.Construct) @property int level();
  @digProperty @property void level(int v);
}

class IfaceBoth : ObjectWrap, IfaceLevel
{
  mixin DigSubclass!"GidgenTestIfaceBoth";

  @digProperty string name = "n";
  private int _level = 1;

  @property int level() { return _level; }
  @property void level(int v) { _level = v; }
}

unittest
{
  auto o = new IfaceBoth;
  int level;
  char* name;
  g_object_get(cast(GObject*)o._cPtr, "name", &name, "level".toStringz, &level, null);
  // Construct applies the interface default (int.init == 0), not the D field initializer
  assert(name.fromStringz == "n" && level == 0 && o.level == 0);
  g_free(name);

  g_object_set(cast(GObject*)o._cPtr, "name", "m".toStringz, "level".toStringz, 9, null);
  assert(o.name == "m" && o.level == 9);

  auto obj = g_object_new(IfaceBoth._getGType, "level", 4, "name".toStringz, "c".toStringz, null);
  auto wrap = ObjectWrap._getDObject!IfaceBoth(obj, Yes.Take);
  assert(wrap.level == 4 && wrap.name == "c");
}

/// Invalid: class property or signal with the same name as one of the interface
unittest
{
  assert(!__traits(compiles, {
    class Clash : ObjectWrap, IfaceNamed
    {
      mixin DigSubclass!"GidgenTestIfaceClashP";
      @digProperty string title;
      @property int id() { return 0; }
      @property void id(int) {}
      @property int hidden() { return 0; }
    }
  }), "Property name clash");
  assert(!__traits(compiles, {
    class Clash : ObjectWrap, IfaceNamed
    {
      mixin DigSubclass!"GidgenTestIfaceClashS";
      @digSignal void renamed(string a, string b) {}
      @property int id() { return 0; }
      @property void id(int) {}
      @property string title() { return null; }
      @property void title(string) {}
      @property int hidden() { return 0; }
    }
  }), "Signal name clash");
  assert(!__traits(compiles, {
    interface Bad
    {
      mixin DigInterface!"GidgenTestIfaceBadProp";
      @digProperty void notAnAccessor(int x);
    }
  }), "Property must be a @property accessor");
}

/// Auto-export does not install a class property that implements an interface property
class IfaceAuto : ObjectWrap, IfaceIdentified
{
  mixin DigObjectExport!("GidgenTestIfaceAuto", "Auto", DigExportFlags.Properties);

  private int _id;
  @property int id() { return _id; }
  @property void id(int v) { _id = v; }
  @property int extra() { return 2; }
}

unittest
{
  auto o = new IfaceAuto;
  auto klass = cast(GObjectClass*)g_type_class_peek(IfaceAuto._getGType);
  auto idSpec = g_object_class_find_property(klass, "id");
  auto extraSpec = g_object_class_find_property(klass, "extra");
  assert(idSpec && idSpec.ownerType == IfaceIdentified._getGType);
  assert(extraSpec && extraSpec.ownerType == IfaceAuto._getGType);

  int id, extra;
  g_object_set(cast(GObject*)o._cPtr, "id", 5, null);
  g_object_get(cast(GObject*)o._cPtr, "id", &id, "extra".toStringz, &extra, null);
  assert(id == 5 && extra == 2);
}
