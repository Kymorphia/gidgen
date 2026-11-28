/// Hidden private D runtime test: first library
module libone;

import gid.gobject2.object : DigNamespace, DigObjectExport, ObjectWrap, digMethod, digProperty;

mixin DigNamespace!("GidgenOne");

class Counter : ObjectWrap
{
  mixin DigObjectExport;

  private int _n;

  this()
  {
    super();
  }

  @digMethod int next()
  {
    return ++_n;
  }

  @digProperty @property int value()
  {
    return _n;
  }

  @property int value(int v)
  {
    return _n = v;
  }
}
