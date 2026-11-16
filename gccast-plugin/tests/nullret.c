/* pass_uncprop: a constant PHI argument on an edge where a condition or
   a switch case makes an SSA name equal to it is replaced by that name.  */
void *g (void *);
int h (int);
short hs (short);
double hd (double);
int k (void);

/* pointer == 0: the true edge records p = 0B */
void *u1 (void *p) { if (p == 0) return 0; return g (p); }
/* pointer != 0: the false edge records p = 0B */
void *u2 (void *p) { if (p != 0) return g (p); return 0; }
/* integer equality with a nonzero constant */
int u3 (int x) { if (x == 5) return 5; return h (x); }
/* _Bool: both edges record a value */
int u4 (_Bool b) { if (b) return 1; return h (2); }
/* _Bool result: b's value on the true edge replaces the constant */
_Bool hb (_Bool);
_Bool u5 (_Bool b, _Bool c) { if (b) return 1; return hb (c); }
/* a switch: switchlower1 turns it into equality tests before uncprop */
int u6 (int x)
{
  int r;
  switch (x)
    {
    case 1: r = 1; break;
    case 700: r = 700; break;
    default: r = k (); break;
    }
  return r;
}
/* parameters narrower than int */
short u7 (short x) { if (x == 3) return 3; return hs (x); }
/* floating point: a zero constant is not recorded (signed zeros), 2.0 is */
double u8 (double x) { if (x == 0.0) return 0.0; return hd (x); }
double u9 (double x) { if (x == 2.0) return 2.0; return hd (x); }
/* inside a loop: the latch edge is ignored */
int u10 (int *a, int n)
{
  int i;
  for (i = 0; i < n; ++i)
    if (a[i] == 0)
      return 0;
  return n;
}
/* the equivalence of a dominating condition reaches nested blocks */
int u11 (int x, int y)
{
  if (x == 4)
    {
      if (y > 0)
        return 4;
      return h (y);
    }
  return h (x);
}
/* an SSA argument that can coalesce with the result is kept, although
   the edge makes it equal to a */
int u13 (int a, int b) { if (a == b) return b; return h (a); }
