/// Optional C header name in DigNamespace
module feat_gir_header;

import gid.gobject2.object : DigObjectExport, DigNamespace, ObjectWrap, digMethod;

mixin DigNamespace!("GidgenHdr", "1.0", "foo/hdr.h");

/// Exported class whose header is foo/hdr.h
class Box : ObjectWrap
{
  mixin DigObjectExport;

  @digMethod int value()
  {
    return 1;
  }
}
