/* ipa_merge_modref_summary_after_inlining on an edge inside an inlined
   body: show_item (loads through its parameter) is inlined into show_cfg,
   itself inlined into show.  compute_parm_map maps the argument through
   the composed jump functions (show_cfg's parameter is show's argument),
   so the IPA summary of show keeps its loads and stays useful: modref2
   prints it as the past summary although show's early summary (calls to
   report; c escapes to keep, so no parameter flags keep it) was useless.  */
extern void report (int);
struct cfg { int n; int vals[8]; };
extern void keep (const struct cfg *);

static void show_item (const struct cfg *c, int i)
{
  report (c->vals[0] + i);
  report (c->vals[1] - i);
  report (c->vals[2] * i);
}

static void show_cfg (const struct cfg *c)
{
  for (int i = 0; i < c->n; i++)
    show_item (c, i);
  report (c->n);
}

void show (const struct cfg *c)
{
  keep (c);
  report (0);
  show_cfg (c);
  report (-1);
}
