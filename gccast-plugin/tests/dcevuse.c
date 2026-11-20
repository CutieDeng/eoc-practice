/* DCE's mark_aliased_reaching_defs_necessary on a call argument that is a
   non-aliased memory reference whose VUSE is the default definition of
   .MEM (a struct parameter passed on by value, no store before it) */
struct rat { int num, den; };
extern void take (struct rat);
extern struct rat make (int);

void f_pass (struct rat q)
{
  take (q);
}

int f_twice (struct rat q, int k)
{
  take (q);
  struct rat r = make (k);
  take (r);
  return q.num + r.den;
}
