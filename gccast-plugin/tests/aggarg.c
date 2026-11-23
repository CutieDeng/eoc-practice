/* A const call reading an aggregate passed by value keeps its VUSE (the
   argument is a memory operand), so DSE keeps the stores that build the
   aggregate: fixup_cfg's update_stmt after local-pure-const must not drop
   it either.  */
typedef struct { int num, den; } Q;
extern long long rescale (long long a, Q b, Q c) __attribute__((const));
extern long long rescale_nc (long long a, Q b, Q c);

long long f (long long a, int d, Q c)
{
  return rescale (a, (Q){ 1, d }, c);
}

long long g (long long a, int d, Q c)
{
  return rescale_nc (a, (Q){ 1, d }, c);
}

static __attribute__((noinline)) long long scale (Q b) { return (long long) b.num * 3 + b.den; }

long long h (int d)
{
  Q q;
  q.num = 2;
  q.den = d;
  return scale (q);
}
