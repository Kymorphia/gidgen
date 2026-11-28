/// Compile with -de. Same as mixin_imports_versioned, but the user imports the
/// unversioned shims (gid.gidgenfeat.*). The mixin still refers to the versioned
/// modules by qualified name (gid.gobject2.object, ...).
module mixin_imports_unversioned;

import mixin_imports_base;
import gid.gidgenfeat.orientable : Orientable;
import gid.gidgenfeat.orientable_mixin;

class MixinImportsUnver : MixinImportsBase, Orientable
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
