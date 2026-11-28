/// Hidden private D runtime test: second library
module libtwo;

import gid.gobject2.object : DigNamespace, DigObjectExport, ObjectWrap, digMethod, digProperty;

mixin DigNamespace!("GidgenTwo");

class Tally : ObjectWrap
{
  mixin DigObjectExport;

  private int _n;

  this()
  {
    super();
  }

  @digMethod int add(int n)
  {
    return _n += n;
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
