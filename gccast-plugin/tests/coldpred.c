/* profile_estimate: PRED_COLD_FUNCTION for a call to a function declared
   cold (also abort, which is noreturn and cold), and PRED_LOOP_GUARD only
   for an inner loop whose header does not dominate the outer loop's
   latch (dominated_by_p (latch, header)).  */
#include <stdlib.h>
extern void report (int) __attribute__((cold));
extern void put (int);
extern int get (int);

int cold_branch (int x)
{
  if (x > 10)
    report (x);
  return x + 1;
}

int abort_branch (int x)
{
  if (x < 0)
    {
      put (x);
      abort ();
    }
  return x * 2;
}

int nested_always (int n, int m)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    for (int j = 0; j < m; j++)
      s += get (i + j);
  return s;
}

int nested_guarded (int n, int m)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      if (get (i))
        for (int j = 0; j < m; j++)
          s += get (j);
      put (i);
    }
  return s;
}

int two_inner (int n, int m)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      for (int j = 0; j < m; j++)
        {
          int r = get (j);
          if (r < 0)
            return -1;
          if (r)
            break;
        }
      for (int k = 0; k < m; k++)
        s += get (k);
    }
  return s;
}
