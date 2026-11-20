/* expand_simple_operations: GCC >= 13 also expands a multiplication by
   an invariant (case MULT_EXPR); in GCC 12 an IV base keeps the name
   of `_52 = _40 * 5', which changes the uses ivopts sees in the
   outer loop after the inner loops were rewritten */
struct frame { unsigned char *d0, *d1; int l0, l1; };

void f_fill (struct frame *f, int h, int w)
{
  for (int i = 0; i < 25; i++)
    {
      for (int y = 0; y < h; y++)
        for (int x = 0; x < w; x++)
          f->d0[y * f->l0 + x] = x + y + i * 3;
      for (int y = 0; y < h / 2; y++)
        for (int x = 0; x < w / 2; x++)
          {
            f->d1[y * f->l1 + x] = 128 + y + i * 2;
            f->d1[y * f->l1 + x + 1] = 64 + x + i * 5;
          }
    }
}
