/// @digSignal connect methods must compile when the user module does not import gulong.
module feat_minimal_import;

import gid.gobject2.object : DigSubclass, ObjectWrap, digSignal;

class MinimalSig : ObjectWrap
{
  mixin DigSubclass!"GidgenTestMinimalSig";

  @digSignal void ping() {}
}

unittest
{
  auto obj = new MinimalSig;
  int n;
  obj.connectPing({ n++; });
  obj.emitPing;
  assert(n == 1);
}
