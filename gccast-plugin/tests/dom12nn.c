/* GCC 12 DOM jump threading with a pointer proved nonnull by a
   dereference (dom_jt_simplifier: vrp_evaluate_conditional with the
   evrp_range_analyzer's ranges; record_ranges_from_stmt infers ~[0, 0]
   for a dereferenced pointer in the walked dominator chain).  After IPA
   inlining of fill_once (called once, too big for the early inliner),
   the pointer PHI <0B, f> feeds `if (g != 0B)'; on the edge where g is
   f, the earlier load f->data proves f nonnull, so both incoming edges
   of the test thread and the block goes away, as in mux.c main
   (write_audio_frame inlined).  GCC >= 13 decides it with the ranger.  */
struct fr { int n; int *data; double t, dt; };
extern struct fr *get (void);
extern void other (struct fr *);
extern void sink (int);

static struct fr *fill_once (struct fr *f, int k)
{
  if (k > 3)
    return 0;
  int *q = f->data;
  for (int i = 0; i < f->n; i++)
    {
      q[i] = (int) (f->t * 100.0);
      f->t += f->dt;
    }
  sink (k);
  return f;
}

void step (int k)
{
  struct fr *f = get ();
  int n = f->n;
  struct fr *g = fill_once (f, k);
  if (g != 0)
    other (g);
  sink (n);
}
