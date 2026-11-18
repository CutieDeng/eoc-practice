/* A two-iteration loop whose body has a diamond (a call on one arm),
   completely unrolled by cunroll.  sink1's split_critical_edges adds the
   forwarder of the empty arm to the existing dominator tree, so it is
   the header's newest dominator son: get_loop_body_in_dom_order visits it
   before the call's block, and the copies are numbered in that order.
   GCC 12's dom3 then records each statement's range as global range
   information before optimizing it, so `t & 1' with t = (int) b folds to
   t (x & C -> x when nonzero_bits (x) & ~C == 0).  */
extern const char *lookup (const char *);
extern char *dup (const char *);
int capture (const char *const *names, const char **saved)
{
  int status = 1;
  for (unsigned long it = 0; it < 2; ++it)
    {
      const char *v = lookup (names[it]);
      saved[it] = v ? dup (v) : 0;
      status &= saved[it] != 0;
    }
  return status;
}
