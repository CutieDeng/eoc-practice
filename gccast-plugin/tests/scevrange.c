/* The ranger's PHI ranges in the strlen pass (loop_optimizer_init and
   scev_initialize; 12.5 bounds_of_var_in_loop, 15.2 range_of_var_in_loop):
   a loop PHI's range is intersected with its evolution's range, from the
   initial value to init + max_loop_iterations * step, so a sprintf %d
   argument derived from an induction variable is known nonnegative (or
   bounded) and its length shorter */
#include <stdio.h>
extern long get (int);

void up (int n)
{
  for (int i = 0; i < n; i++)
    printf ("plane %d\n", i);
}

void down (int n)
{
  for (int i = n; i > 0; i--)
    printf ("%d,", i);
}

void counted (void)
{
  for (int i = 0; i < 100; i++)
    printf ("%d;", i);
}

void conv (long *a, int n)
{
  for (int i = 0; i < n; i++)
    {
      a[i] = get (i);
      printf ("%d:%ld\n", i, a[i]);
    }
}
