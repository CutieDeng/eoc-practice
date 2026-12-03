/* fold_using_range::condexpr_adjust: LIM turns the invariant PHI of the
   diamond into V = COND ? A : B, cunroll exposes the check on the second
   iteration's PREV, and GCC 15's dom3 folds it when the range of V is
   known.  c1, c2: V keeps the PHI's global range from dom2.  d1-d7: the
   condition depends on X, whose final value sccp replaces after LIM, so V
   has no global range and only the narrowed arms decide (GCC 12's dom3
   folds none of them) */
void g (int);
/* op1 narrowed on the true edge: a in [4, 13] */
void c1 (unsigned a, unsigned *p)
{
  unsigned prev = 2;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a - 4u;
      unsigned v;
      if (t < 10u) v = a; else v = 0;
      if (k == 1 && prev == 2u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* op2 narrowed on the false edge */
void c2 (unsigned a, unsigned *p)
{
  unsigned prev = 7;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a - 4u;
      unsigned v;
      if (t < 10u) v = 0; else v = a;
      if (k == 1 && prev == 7u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* op1 narrowed on the true edge: a in [4, 9] */
void d1 (unsigned a, unsigned *p)
{
  unsigned x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  unsigned prev = 11;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a + x - 8u;
      unsigned v;
      if (t < 6u) v = a; else v = 0;
      if (k == 1 && prev == 11u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* op2 narrowed on the false edge */
void d2 (unsigned a, unsigned *p)
{
  unsigned x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  unsigned prev = 7;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a + x - 8u;
      unsigned v;
      if (t < 6u) v = 0; else v = a;
      if (k == 1 && prev == 7u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* through a shift */
void d3 (unsigned a, unsigned *p)
{
  unsigned x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  unsigned prev = 40;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = (a >> x) + x;
      unsigned v;
      if (t < 6u) v = a; else v = 0;
      if (k == 1 && prev == 40u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* two SSA names in the condition */
void d5 (unsigned a, unsigned b, unsigned *p)
{
  unsigned x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  unsigned prev = 11;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a + x - 8u;
      unsigned v;
      if (t < b) v = a; else v = 0;
      if (k == 1 && prev == 11u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* both arms SSA names */
void d6 (unsigned a, unsigned *p)
{
  unsigned x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  unsigned prev = 11;
  for (int k = 0; k < 2; k++)
    {
      unsigned t = a + x - 8u;
      unsigned v;
      if (t < 6u) v = a; else v = a + 20u;
      if (k == 1 && prev == 11u) g (0);
      prev = v;
      p[k] = v;
    }
}
/* signed */
void d7 (int a, int *p)
{
  int x = 0;
  for (int j = 0; j < 4; j++) { x += 1; p[j + 8] = x; }
  int prev = 11;
  for (int k = 0; k < 2; k++)
    {
      int t = a * x;
      int v;
      if (t < 37 && t > 0) v = a; else v = 0;
      if (k == 1 && prev == 11) g (0);
      prev = v;
      p[k] = v;
    }
}
