/* Load two DiG libraries that each have a private static D runtime. */
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <glib-object.h>

typedef GType (*get_type_fn)(void);
typedef GObject *(*new_fn)(void);
typedef int (*int_fn)(GObject *);
typedef int (*add_fn)(GObject *, int);

static void *must(void *p, const char *what)
{
  if (!p)
  {
    fprintf(stderr, "%s: %s\n", what, dlerror());
    exit(1);
  }
  return p;
}

int main(void)
{
  void *one = must(dlopen("libgidgen-one.so", RTLD_NOW), "dlopen libgidgen-one");
  void *two = must(dlopen("libgidgen-two.so", RTLD_NOW), "dlopen libgidgen-two");

  get_type_fn one_type = must(dlsym(one, "gidgen_one_counter_get_type"), "get_type one");
  get_type_fn two_type = must(dlsym(two, "gidgen_two_tally_get_type"), "get_type two");
  new_fn one_new = must(dlsym(one, "gidgen_one_counter_new"), "new one");
  new_fn two_new = must(dlsym(two, "gidgen_two_tally_new"), "new two");
  int_fn one_next = must(dlsym(one, "gidgen_one_counter_next"), "next");
  add_fn two_add = must(dlsym(two, "gidgen_two_tally_add"), "add");

  GType ta = one_type();
  GType tb = two_type();
  if (ta == 0 || tb == 0 || ta == tb)
  {
    fprintf(stderr, "unexpected GTypes: %lu %lu\n", (unsigned long)ta, (unsigned long)tb);
    return 1;
  }

  GObject *a = one_new();
  GObject *b = two_new();
  if (one_next(a) != 1 || one_next(a) != 2)
  {
    fprintf(stderr, "counter next failed\n");
    return 1;
  }
  if (two_add(b, 5) != 5 || two_add(b, 7) != 12)
  {
    fprintf(stderr, "tally add failed\n");
    return 1;
  }

  int av = -1, bv = -1;
  g_object_get(a, "value", &av, NULL);
  g_object_get(b, "value", &bv, NULL);
  if (av != 2 || bv != 12)
  {
    fprintf(stderr, "g_object_get failed: %d %d\n", av, bv);
    return 1;
  }

  g_object_set(a, "value", 9, NULL);
  g_object_get(a, "value", &av, NULL);
  if (av != 9)
  {
    fprintf(stderr, "g_object_set failed: %d\n", av);
    return 1;
  }

  g_object_unref(a);
  g_object_unref(b);
  printf("hidden runtime test passed (C)\n");
  return 0;
}
