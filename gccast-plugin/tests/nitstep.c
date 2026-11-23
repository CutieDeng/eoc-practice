/* Number of iterations of an exit IV < BOUND with a non-unit step
   (number_of_iterations_lt: DELTA mod STEP is not constant, so not the
   number_of_iterations_lt_to_ne route; assert_no_overflow_lt and
   assert_loop_rolls_lt, then (delta + step - 1) / step).  ivopts uses it
   to replace the exit test by a pointer IV compared with the final value,
   as mux.c main's argv loop (i += 2 while i + 1 < argc).  The unsigned
   FLOOR_DIV_EXPR folds to TRUNC_DIV_EXPR (match.pd); GCC 15 then
   canonicalizes the unsigned division by a power of 2 to a shift.  */
extern void opt2 (const char *, const char *);
extern void use (int);

void pairs (int argc, char **argv)
{
  for (int i = 2; i + 1 < argc; i += 2)
    opt2 (argv[i], argv[i + 1]);
}

void thirds (int n, int *a)
{
  for (int i = 0; i < n; i += 3)
    use (a[i]);
}

void down (int n, int *a)
{
  for (int i = n; i > 0; i -= 2)
    use (a[i]);
}

unsigned quarter (unsigned x)
{
  return x / 4;
}
