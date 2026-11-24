/* forward_propagate_addr_expr into a dereference whose pointer type
   differs from the address's: show_item (const int *p) is inlined with
   p = &c->vals[i]; the load *p (p[0]) is MEM [(const int *)_7] with
   _7 = &c->vals[i] (a variable index: no constant offset), and forwprop
   folds it keeping the alias pointer type (const int *): fold_convert gives
   the zero offset that type, so the reference is
   MEM <const struct cfg> [(const int *)c].vals[i], not c->vals[i].
   (Only p[0]: a second use keeps _7 alive until laddress, not ported.)  */
extern void report (int);
extern int verbose;

struct cfg { int n; int vals[8]; };

static void show_item (const int *p, int i)
{
  if (verbose)
    report (i);
  report (p[0] + i);
}

static void show_cfg (const struct cfg *c)
{
  for (int i = 0; i < c->n; i++)
    show_item (&c->vals[i], i);
  report (c->n);
}

void show (const struct cfg *c)
{
  report (0);
  show_cfg (c);
  report (-1);
}
