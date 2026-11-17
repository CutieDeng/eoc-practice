/* symtab_node::needed_p beyond TREE_PUBLIC: a static function with
   __attribute__((used)) is analyzed although nothing calls it, and what it
   calls is reached through it; an unused static without the attribute is
   never compiled.  dump_function_to_file prints DECL_ATTRIBUTES as an
   __attribute__((...)) line before the signature.  */
static int helper (char *q) { return *q++ + 3; }
static int __attribute__((used)) kept (char *q) { int r = helper (q); return r + *q++; }
static int dropped (char *q) { return *q++ - 1; }
int __attribute__((noinline)) pub (char *q) { return *q++ + 2; }
int __attribute__((used, noinline)) both (char *q) { int t = pub (q); return t * *q++; }
