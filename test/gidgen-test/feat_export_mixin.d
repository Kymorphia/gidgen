/// Auto-export skips members of template mixins from other modules (such as std.signals.Signal), and classes with
/// many members (widgets) don't exceed the template nesting limit
module feat_export_mixin;

import export_mixin_helper;
import gid.gobject2.object : DigExportFlags, DigObjectExport, DigNamespace, ObjectWrap, digProperty;
import gid.gobject2.dig_method : _dExportMethods, _dIsAutoPropertyMember;

mixin DigNamespace!("GidgenMixin", "gidgen_mixin");

mixin template LocalMix()
{
  int localTwice(int x) // Same module as the class: auto-exported like a member declared in the class
  {
    return 2 * x;
  }
}

/// D class with a mixin from another module and one from this module
class MixinUser : ObjectWrap
{
  mixin Notifier!(string) changed;
  mixin LocalMix;
  mixin("int strMix() nothrow { return 3; }"); // String mixin in the class body: auto-exported
  mixin DigObjectExport!(null, "User", DigExportFlags.Methods | DigExportFlags.Properties); // After the mixins

  int add(int a, int b) nothrow
  {
    return a + b;
  }

  @property int level() nothrow
  {
    return _level;
  }

  @property void level(int v) nothrow
  {
    _level = v;
  }

  private int _level;
}

/// Plain D class with more members than the template nesting limit
class ManyMembers : ObjectWrap
{
  static foreach (i; 0 .. 600)
    mixin("void m" ~ i.stringof ~ "() nothrow {}");
}

/// DigObjectExport subclass of the large class, with an explicit property
class ManyChild : ManyMembers
{
  mixin DigObjectExport!(null, "Many", DigExportFlags.Methods);

  @digProperty int count;

  int child() nothrow
  {
    return 1;
  }
}

private string[] exportedNames(T)()
{
  string[] names;
  foreach (m; _dExportMethods!T)
    names ~= m.name;
  return names;
}

unittest
{
  import std.algorithm : sort;

  assert(exportedNames!MixinUser.sort.release == ["add", "local_twice", "str_mix"], exportedNames!MixinUser.stringof);
  static assert(_dIsAutoPropertyMember!(MixinUser, "level"));
  static assert(!_dIsAutoPropertyMember!(MixinUser, "slotCount"));
  assert(exportedNames!ManyChild == ["child"]);

  auto u = new MixinUser;
  string got;
  u.changed.connect((string s) { got = s; });
  u.changed.emit("x");
  assert(got == "x" && u.changed.slotCount == 1);

  auto c = new ManyChild;
  c.count = 3;
  assert(c.count == 3);
}
