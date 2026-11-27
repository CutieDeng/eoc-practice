/* match.pd comparisons of MIN / MAX (12.5:3252-3300, 15.2:4711-4762).
   c1 / a1: MIN (x, 0) < 0 -- GCC 15's "MIN (X, Y) < X -> X > Y" gives
   x < 0 at once; GCC 12 has only the eq / ne forms and goes through
   "MIN (X, C1) < C2 -> X < C2 || C1 < C2", building x < 0 as a statement
   that forwprop folds into the condition.  c2: MAX (x, 5) > 3 is true
   (the built comparison is left unused); c3: MIN (x, 7) <= 3 is
   x <= 3; eq: MIN (x, 5) == 7 is false, MIN (x, 5) == 2 is x == 2; d:
   x >= MIN (x, y) is true.  */
extern int get (void);
extern void use (int);

int c1 (void) { int x = get (); int m = x < 0 ? x : 0; use (m); if (m < 0) return 1; return 0; }
int a1 (void) { int x = get (); int m = x < 0 ? x : 0; use (m); _Bool b = m < 0; return b; }
int c2 (void) { int x = get (); int m = x > 5 ? x : 5; use (m); if (m > 3) return 1; return 0; }
int c3 (void) { int x = get (); int m = x < 7 ? x : 7; use (m); if (m <= 3) return 1; return 0; }
int eq (void)
{
  int x = get ();
  int m = x < 5 ? x : 5;
  use (m);
  if (m == 7)
    return 3;
  if (m == 2)
    return 1;
  return 0;
}
int d (void)
{
  int x = get (), y = get ();
  int m = x < y ? x : y;
  use (m);
  if (x >= m)
    return 1;
  return 0;
}
