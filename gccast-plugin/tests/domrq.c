/* DOM's ranger as get_range_query (cfun) (GCC >= 13: enable_ranger in
   pass_dominator): while threading the outer loop's latch, fold_binary
   of `ivtmp != 0` (simplify_control_stmt_condition_1) applies match.pd's
   (cmp (nop_convert? @0) integer_zerop) and asks tree_expr_nonzero_p,
   i.e. the ranger's range_of_expr without a statement, before the path
   query asks for the header PHI.  The PHI depends on the decrement
   (range_of_phi's register_dependency), which became newer, so it is
   recomputed: the exported ranges are [1, 4294967294] and
   [0, 4294967294] (15.2) */
struct F { short *data; int n; int ch; };
extern int writable (struct F *);
extern void encode (struct F *);
extern void die (void);
void frames (struct F *f, float tincr)
{
  float t = 0;
  for (int i = 0; i < 200; i++)
    {
      if (writable (f) < 0)
        die ();
      short *s = f->data;
      for (int j = 0; j < f->n; j++)
        {
          s[2 * j] = (int) (t * 10000);
          s[2 * j + 1] = s[2 * j];
          t += tincr;
        }
      encode (f);
    }
}
