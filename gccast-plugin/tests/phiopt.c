/* pass_phiopt's match_simplify_replacement with the match.pd rule
   "(cond @0 INTEGER_CST@1 INTEGER_CST@2)": a ? 1 : 0 and a ? 0 : 1.
   phiopt1 (early) rejects the results but still builds and discards the
   sequences, which takes and releases SSA names (the free list order shows
   in later names, e0); a late instance turns the half-diamond into
   straight-line code (p9, q9, b9).  */
int e0 (int *p, int n, int c)
{
  int i = 0, s = 0;
  if (c)
    i = 1;
  while (i < n)
    {
      s += p[i];
      i++;
    }
  return s;
}

int p9 (int c) { int i = 0; if (c) i = 1; return i; }
int q9 (int c) { int i = 1; if (c) i = 0; return i; }
_Bool b9 (int c) { _Bool r = 0; if (c > 3) r = 1; return r; }
int n9 (int c, int x) { int r = x; if (c) r = x + 1; return r; }
