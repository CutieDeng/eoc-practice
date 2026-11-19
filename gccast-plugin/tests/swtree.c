/* switch lowering into balanced decision trees, a switch inlined at IPA
   time, PHIs of string constants (alignment in CCP, distinct values in
   DOM), GCC 12's legacy value ranges in DOM */
extern void use (const char *);
extern void usei (int);
extern int next (void);

static const char *name_of (int t)
{
  switch (t)
    {
    case 1: return "one";
    case 2: return "two";
    case 3: return "three";
    case 4: return "four";
    case 5: return "five";
    case 6: return "six";
    case 7: return "seven";
    case 8: return "eight";
    case 9: return "nine";
    case 10: return "ten";
    default: return "other";
    }
}

void f_names (int n)
{
  for (int i = 0; i < n; i++)
    use (name_of (next ()));
}

int f_sw5 (int x)
{
  switch (x)
    {
    case 1: usei (10); break;
    case 3: usei (30); break;
    case 5: usei (50); break;
    case 7: usei (70); break;
    case 9: usei (90); break;
    }
  return x;
}

int f_sw4 (int x)
{
  switch (x)
    {
    case 2: usei (2); break;
    case 4: usei (4); break;
    case 6: usei (6); break;
    case 8: usei (8); break;
    default: usei (0); break;
    }
  return x;
}

int f_sw3 (int x)
{
  switch (x)
    {
    case 3: usei (3); break;
    case 5: usei (5); break;
    case 9: usei (9); break;
    }
  return x;
}
