/* Logical not of a _Bool: the C front end gives `(int) !b`; gimple_boolify's
   fold_convert to boolean_type_node folds the two conversions in a row.  */
int h (int);

int b1 (_Bool b) { if (!b) return 0; return h (3); }
int b2 (_Bool b) { return !b; }
_Bool b3 (_Bool b) { return !b; }
int b4 (_Bool b, _Bool c) { if (!b && c) return 1; return h (4); }
int b5 (_Bool *p)
{
  int n = 0;
  while (!*p)
    n = h (n);
  return n;
}
int b6 (int x) { if (!x) return 0; return h (5); }
int b7 (unsigned char c) { if (!c) return 1; return h (c); }
/* ~X cmp C with an ordering comparison (swapped to X > ~C) */
int b8 (unsigned x)
{
  unsigned y = ~x;
  if (y < 5)
    return h (1);
  return 0;
}
/* a sign change at the same precision: (int) u == 7 -> u == 7 */
int b9 (unsigned u)
{
  int s = (int) u;
  if (s == 7)
    return h (2);
  return 0;
}
