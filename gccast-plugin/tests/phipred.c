/* phiopt's empty_block_p (gimple_empty_block_p, 12.5 and 15.2) skips
   GIMPLE_PREDICT and GIMPLE_NOP statements: an early `return r' inside
   `if (r < 0)' leaves a middle block holding only the early-return
   prediction, and phiopt1 still turns r < 0 ? r : 0 into MIN_EXPR <r, 0>
   (lo) or r > 9 ? r : 9 into MAX_EXPR (hi); sel's middle block keeps a
   call and stays.  */
extern int step (int);
extern int other (void);

int lo (int x)
{
  int r = step (x);
  if (r < 0)
    return r;
  return 0;
}

int hi (int x)
{
  int r = step (x);
  if (r > 9)
    return r;
  return 9;
}

int sel (int x)
{
  int r = step (x);
  if (r < 0)
    return other ();
  return 0;
}
