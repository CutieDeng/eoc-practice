/* A nameless record type in a dump: dump_generic_node prints "union " or
   "struct " and then print_struct_decl (no TDF_SLIM): a newline, "{" at
   the current spc, each field through print_declaration at spc + 2, "}"
   at spc.  The spc is the bind's indent for a GIMPLE_BIND variable
   (.gimple: 0 for the outer bind, more for inner ones) and 2 for the
   local declarations of a function dump.  The C front end's TYPE_DECL
   for the tag prints "typedef union " TYPE " union" TYPE (no space after
   "union").  */
extern void see (const void *, int);

unsigned short swap (unsigned short x)
{
  union {
    unsigned char b8[2];
    unsigned short b16;
  } t;
  t.b8[1] = (unsigned char) (x >> 8);
  t.b8[0] = (unsigned char) x;
  return t.b16;
}

int pairs (int a, int b)
{
  struct {
    int lo;
    struct { short x; short y; } in;
  } p;
  p.lo = a;
  p.in.x = (short) b;
  p.in.y = (short) (b >> 16);
  see (&p, sizeof p);
  if (a > b)
    {
      struct { char c[3]; } q;
      q.c[0] = (char) a;
      see (&q, 3);
    }
  return p.lo + p.in.y;
}
