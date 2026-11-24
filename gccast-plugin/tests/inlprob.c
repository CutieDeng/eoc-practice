/* profile_estimate keeps edge probabilities that are already set: early
   inlining copies the blocks of a callee whose profile was estimated
   first (with its probabilities), and combine_predictions_for_bb updates
   nothing when no successor probability is unknown, so the inlined
   branch keeps the callee's probability (20.24% here) rather than
   the 33% the caller's own predictors combine to.  */
extern int probe (int);
extern int act (int);
extern void note (int);

static inline __attribute__ ((always_inline)) int isset (int fd)
{
  if (probe (fd))
    return act (fd);
  return 0;
}

int caller (int fd)
{
  int r = 0;
  note (fd);
  if (isset (fd))
    r = 1;
  note (r);
  return r;
}
