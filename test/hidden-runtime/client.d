/// D program that loads two DiG libraries, each with its own private static D runtime, through their C API.
module client;

import core.sys.posix.dlfcn;
import std.stdio;
import std.string : fromStringz;

extern (C) void g_object_unref(void* obj);

void* must(void* p, string what)
{
  if (!p)
  {
    stderr.writeln(what, ": ", dlerror().fromStringz);
    throw new Exception(what);
  }
  return p;
}

void main()
{
  auto one = must(dlopen("libgidgen-one.so", RTLD_NOW), "dlopen libgidgen-one");
  auto two = must(dlopen("libgidgen-two.so", RTLD_NOW), "dlopen libgidgen-two");

  alias GetType = extern (C) size_t function();
  alias New = extern (C) void* function();
  alias Next = extern (C) int function(void*);
  alias Add = extern (C) int function(void*, int);

  auto aType = (cast(GetType)must(dlsym(one, "gidgen_one_counter_get_type"), "get_type one"))();
  auto bType = (cast(GetType)must(dlsym(two, "gidgen_two_tally_get_type"), "get_type two"))();
  if (aType == 0 || bType == 0 || aType == bType)
    throw new Exception("unexpected GTypes");

  auto a = (cast(New)must(dlsym(one, "gidgen_one_counter_new"), "new one"))();
  auto b = (cast(New)must(dlsym(two, "gidgen_two_tally_new"), "new two"))();
  auto next = cast(Next)must(dlsym(one, "gidgen_one_counter_next"), "next");
  auto add = cast(Add)must(dlsym(two, "gidgen_two_tally_add"), "add");
  if (next(a) != 1 || next(a) != 2 || add(b, 5) != 5 || add(b, 7) != 12)
    throw new Exception("method calls failed");

  g_object_unref(a);
  g_object_unref(b);
  writeln("hidden runtime test passed (D)");
}
