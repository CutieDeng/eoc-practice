/* GCC 12 DOM takes its ranges from evrp_range_analyzer: a PHI's range is
   the union of its arguments' lattice values (their ranges at the
   definitions), not of their ranges on the incoming edges.  Every path to
   `end' has ret < 0, so GCC 15's ranger knows ret_N < 0 at the PHI and
   simplifies (ret < 0) & (ret != C) to ret != C; GCC 12 keeps the &.  */
extern int op (int);
extern void fin (void);
extern void report (int);

int vrphi (int a)
{
  int ret;
  if ((ret = op (a)) < 0)
    goto end;
  if ((ret = op (a + 1)) < 0)
    goto end;
  if ((ret = op (a + 2)) < 0)
    goto end;
  return 0;
end:
  fin ();
  if (ret < 0 && ret != -541478725)
    report (ret);
  return 1;
}
