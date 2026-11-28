/// ObjectWrap subclass that imports gid.gobject2.object, so the user test modules
/// can mix in a binding interface without importing that module themselves.
module mixin_imports_base;

import gid.gobject2.object;

class MixinImportsBase : ObjectWrap
{
  mixin DigSubclass!"GidgenTestMixinImportsBase";
}
