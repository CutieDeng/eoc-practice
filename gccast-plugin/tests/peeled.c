/* simplify_peeled_chrec: the header PHI `_72 = PHI <_32 (latch), 0>' with
   `_32 = (unsigned long) i_55' does not lead back to itself, so the
   evolution is a peeled chrec (0, {1, +, 1}); 0 + 1 equals the latch
   value's start, which makes it {0, +, 1}, a biv for ivopts (the
   address uses get a pointer IV) */
struct mv { int source; unsigned char w, h; short sx, sy, dx, dy; unsigned long long flags; int mx, my; unsigned short scale; };
struct side { void *data; int size; };
extern void show (int, int, int, int);

void f_scan (struct side *sd)
{
  const struct mv *mvs = (const struct mv *) sd->data;
  for (int i = 0; i < sd->size / sizeof (*mvs); i++)
    {
      const struct mv *mv = &mvs[i];
      show (mv->source, mv->w, mv->mx, mv->scale);
    }
}
