/// Optional C header name: another namespace includes foo/hdr.h
module feat_gir_header_user;

import feat_gir_header : Box;
import gid.gobject2.object : DigGirInfo, DigObjectExport, DigNamespace, ObjectWrap, digGirHeader, digGirXml;
import std.algorithm : canFind;

mixin DigNamespace!("GidgenHdrUser", "1.0");

/// Subclass of a class whose namespace chose a header name
class UserBox : Box
{
  mixin DigObjectExport;
}

unittest
{
  import std.array : split;
  import std.file : mkdirRecurse, rmdirRecurse, tempDir, write;
  import std.path : buildPath;
  import std.process : execute, executeShell;

  static assert(_gidNamespaceHeader == "gidgen_hdr_user.h");

  auto xml = digGirXml!(DigGirInfo("GidgenHdr", "x.so"), imported!"feat_gir_header");
  assert(xml.canFind(`<c:include name="foo/hdr.h"/>`));
  assert(!xml.canFind(`<c:include name="gidgen_hdr.h"/>`));

  auto h = digGirHeader!(DigGirInfo("GidgenHdr", "x.so"), imported!"feat_gir_header");
  assert(h.canFind("#ifndef FOO_HDR_H
#define FOO_HDR_H
"));
  assert(h.canFind("/* foo/hdr.h:"));

  auto uh = digGirHeader!(DigGirInfo("GidgenHdrUser", "x.so"), feat_gir_header_user);
  assert(uh.canFind("#include <foo/hdr.h>
"));
  auto uxml = digGirXml!(DigGirInfo("GidgenHdrUser", "x.so"), feat_gir_header_user);
  assert(uxml.canFind(`<include name="GidgenHdr" version="1.0"/>`));

  auto dir = buildPath(tempDir, "gidgen-test-header-name");
  mkdirRecurse(buildPath(dir, "foo"));
  scope(exit) rmdirRecurse(dir);
  write(buildPath(dir, "foo/hdr.h"), h);
  write(buildPath(dir, "gidgen_hdr_user.h"), uh);
  write(buildPath(dir, "test.c"), "#include <gidgen_hdr_user.h>\n");
  auto cflags = executeShell("pkg-config --cflags gobject-2.0");
  assert(cflags.status == 0, cflags.output);
  auto res = execute(["gcc", "-fsyntax-only", "-Wall", "-Werror", "-I" ~ dir] ~ cflags.output.split
    ~ buildPath(dir, "test.c"));
  assert(res.status == 0, res.output);
}
