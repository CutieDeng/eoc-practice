/* clean_up_loop_closed_phi (GCC >= 13): a virtual loop-closed PHI is
   removed with SET_USE on each use, which moves only the virtual operand
   of the call after the loop; its other uses keep their places, so
   modref2's walk over the uses of `f' starts with the call in the loop
   (relinked when fre1 rewrote its arguments) */
#include <stdio.h>
extern void enc (void *, void *, int, FILE *);
void *ctx;

int main (int argc, char **argv)
{
  const char *name = argv[1];
  FILE *f = fopen (name, "wb");
  if (!f)
    return 1;
  int buf[4];
  for (int i = 0; i < 25; i++)
    {
      buf[i & 3] = i;
      enc (ctx, buf, i, f);
    }
  enc (ctx, 0, 0, f);
  fclose (f);
  return 0;
}
