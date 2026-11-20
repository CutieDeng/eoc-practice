/* Loops copied by inlining (tree-inline.cc copy_cfg_body / copy_loops):
   the copies are numbered in a preorder walk of the callee's loop tree
   (children latest-numbered first), every copied block but the loops'
   headers and latches keeps the call site's loop_father until the
   cleanup's repair_loop_structures, so a copied preheader of an inner
   loop survives that cleanup; flow_loops_find then re-inserts the loops
   in RPO (create_preheaders' walk order).  A callee with two loop nests
   inlined into a loop (IPA inlining), a small loop inlined early */
extern void sink (unsigned char *);
extern void use (int);

static void fill (unsigned char *d, int ls, int w, int h, int i)
{
  for (int y = 0; y < h; y++)
    for (int x = 0; x < w; x++)
      d[y * ls + x] = x + y + i * 3;
  for (int y = 0; y < h / 2; y++)
    for (int x = 0; x < w / 2; x++)
      d[y * ls + x + 4096] = 128 + y + i * 2;
}

int frames (unsigned char *d, int ls)
{
  for (int i = 0; i < 100; i++)
    {
      fill (d, ls, 320, 240, i);
      sink (d);
    }
  return 0;
}

static inline int sum4 (const int *p)
{
  int s = 0;
  for (int k = 0; k < 4; k++)
    s += p[k];
  return s;
}

void rows (const int *m, int n)
{
  for (int r = 0; r < n; r++)
    use (sum4 (m + 4 * r));
}
