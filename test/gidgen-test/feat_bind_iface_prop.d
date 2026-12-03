/// Binding-interface override_property (DigSubclass)
module feat_bind_iface_prop;

import gid.gidgenfeat1.orientable : Orientable;
import gid.gidgenfeat1.orientable_mixin;
import gid.gobject2.c.functions;
import gid.gobject2.c.types;
import gid.gobject2.object : DigSubclass, ObjectWrap, digProperty;
import std.string : fromStringz, toStringz;

/// D class that implements the GidgenFeat Orientable binding interface
class BindOrient : ObjectWrap, Orientable
{
  mixin DigSubclass!"GidgenTestBindOrient";
  mixin OrientableT!();

  private int _orientation = 1;

  override @property int orientation() nothrow
  {
    return _orientation;
  }

  override @property void orientation(int v) nothrow
  {
    _orientation = v;
  }
}

private extern(C) void onOrientNotify(GObject* obj, GParamSpec* pspec, void* data) nothrow
{
  *cast(int*)data += 1;
}

unittest
{
  static assert(__traits(hasMember, Orientable, "_gidIfaceProperties"));

  auto o = new BindOrient;
  assert(o.orientation == 1);

  auto gobj = cast(GObject*)o._cPtr;
  int v;
  g_object_get(gobj, "orientation", &v, null);
  assert(v == 1);

  auto klass = cast(GObjectClass*)g_type_class_peek(BindOrient._getGType);
  auto spec = g_object_class_find_property(klass, "orientation");
  assert(spec && spec.ownerType == Orientable._getGType);

  int notifies;
  g_signal_connect_data(gobj, "notify::orientation".toStringz, cast(GCallback)&onOrientNotify, &notifies, null,
    GConnectFlags.Default);

  g_object_set(gobj, "orientation", 2, null);
  assert(o.orientation == 2 && notifies == 1);
  g_object_get(gobj, "orientation", &v, null);
  assert(v == 2);

  g_object_set(gobj, "orientation", 2, null); // Unchanged: no notify (ExplicitNotify)
  assert(notifies == 1);

  o.orientation = 3; // Direct setter does not notify (same as class properties)
  assert(o.orientation == 3 && notifies == 1);
}

unittest
{
  assert(!__traits(compiles, {
    class Missing : ObjectWrap, Orientable
    {
      mixin DigSubclass!"GidgenTestBindOrientMissing";
      mixin OrientableT!();
    }
  }), "Missing accessors is a compile error");

  assert(!__traits(compiles, {
    class Clash : ObjectWrap, Orientable
    {
      mixin DigSubclass!"GidgenTestBindOrientClash";
      mixin OrientableT!();
      @digProperty int orientation;
    }
  }), "Class @digProperty with the same name is a compile error");
}
