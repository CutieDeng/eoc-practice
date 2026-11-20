/* The order of SSA name releases in a pass (FREE_SSANAMES_QUEUE): DOM's
   jump threading duplicates the blocks after `planar ? .. : ..`, the CFG
   cleanup removes the originals (their virtual definitions are released
   at once) and update_ssa then releases the names registered for the
   update, in ascending version order.  Loop init's loop-closed SSA
   rewrite takes the released versions in that order */
#include <stdio.h>
extern void md5_init (void *);
extern void md5_sum (unsigned char *, const unsigned char *, unsigned long);
extern int bps (int);
struct Fr { unsigned char **ext; int format; int nb; };

static int process (struct Fr *f, void *md5, int planar, int channels)
{
  int planes = planar ? channels : 1;
  int b = bps (f->format);
  int plane_size = b * f->nb * (planar ? 1 : channels);
  unsigned char cs[16];
  for (int i = 0; i < planes; i++)
    {
      md5_init (md5);
      md5_sum (cs, f->ext[i], plane_size);
      fputs ("plane: 0x", stdout);
      for (int j = 0; j < 16; j++)
        fprintf (stdout, "%02X", cs[j]);
      fputc ('\n', stdout);
    }
  fputc ('\n', stdout);
  return 0;
}

int run (struct Fr *f, void *md5, int planar, int channels, int n)
{
  int err = 0;
  for (int k = 0; k < n; k++)
    {
      err = process (f, md5, planar, channels);
      if (err < 0)
        break;
    }
  return err;
}
