/// Compile with -de. Mixes a binding interface into a class that does not import
/// gid.gobject2.object (only the interface, its mixin, and a local base).
module mixin_imports_versioned;

import mixin_imports_base;
import gid.gidgenfeat1.orientable : Orientable;
import gid.gidgenfeat1.orientable_mixin;

class MixinImportsVer : MixinImportsBase, Orientable
{
  mixin OrientableT!();

  private int _orientation;

  override @property int orientation() nothrow
  {
    return _orientation;
  }

  override @property void orientation(int v) nothrow
  {
    _orientation = v;
  }
}
