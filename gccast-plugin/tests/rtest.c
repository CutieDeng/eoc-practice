/* reassoc range tests: optimize_range_tests within a BIT_AND / BIT_IOR
   operand list and maybe_optimize_range_tests across conditions */
extern int g (int);
extern unsigned short VID, PID;

/* xor: x == 45 || x == 47 -> (x & -3) == 45 */
int
f1 (char *s)
{
  char c = s[0];
  return (c == '-') | (c == '/');
}

/* diff: x == 43 || x == 75 -> ((x - 43) & ~32) == 0 */
int
f2 (int x)
{
  return (x == 43) | (x == 75);
}

/* merged ranges: x >= 2 && x <= 5 */
int
f3 (int x)
{
  return (x >= 2) & (x <= 5);
}

/* inter-bb: VID == 0 && PID == 0 -> (PID | VID) == 0 */
void
f4 (void)
{
  if (VID == 0 && PID == 0)
    {
      VID = 1;
      PID = 2;
    }
}

/* adjacent values merge: x == 3 || x == 4 -> x - 3 <= 1 */
int
f5 (int x)
{
  if (x == 3 || x == 4)
    return g (x);
  return 0;
}

/* cmp_bitwise, a power of two bound: x < 8 && y < 8 -> (x | y) < 8 */
int
f7 (unsigned x, unsigned y)
{
  if (x < 8 && y < 8)
    return g (2);
  return 0;
}

/* cmp_bitwise, signed < 0 (reassoc2 only): x < 0 && y < 0 */
int
f8 (int x, int y)
{
  if (x < 0 && y < 0)
    return g (3);
  return 0;
}

/* different precisions in one chain: kept apart */
int
f9 (int x, short y)
{
  if (x == 0 && y == 0)
    return g (4);
  return 0;
}

/* match.pd (x == -1) & (y == -1) -> (x & y) == -1 once ifcombine made
   the condition a BIT_AND (forwprop1) */
int
f6 (int x, int y)
{
  if (x == -1 && y == -1)
    return g (1);
  return 0;
}

/* the | / != form written with bitwise operators */
int
f10 (int x, unsigned y)
{
  return (x != 0) | (y != 0);
}

/* the == 0 form in GIMPLE: (x == 0) & (y == 0) -> (x | y) == 0 */
int
f11 (int x, int y)
{
  if (x == 0 && y == 0)
    return g (5);
  return 0;
}
