/* the loop array kept across passes: ethread threads the entry edge of a
   loop into its header (mark_loop_for_removal), the cleanup's
   fix_loop_structure rediscovers it under a new number; ch2 moves loop
   headers while the loops keep their numbers, which the later
   "Created preheader block for loop N" lines show */
extern int recv (void);
extern void *side (void);
extern int count (void *);
extern void show (void *, int);
extern void unref (void);
extern int more (int);
extern void work (int, int);

int f_thread (void)
{
  int ret = recv ();
  if (ret < 0)
    return ret;
  while (ret >= 0)
    {
      ret = recv ();
      if (ret == -35 || ret == -541478725)
        break;
      else if (ret < 0)
        return ret;
      if (ret >= 0)
        {
          void *sd = side ();
          if (sd)
            for (int i = 0; i < count (sd); i++)
              show (sd, i);
          unref ();
        }
    }
  return 0;
}

struct pic { int w, h; };

void f_ch (struct pic *p, int n)
{
  for (int i = 0; i < n; i++)
    {
      for (int y = 0; y < p->h; y++)
        for (int x = 0; x < p->w; x++)
          work (x, y);
      for (int y = 0; y < p->h / 2; y++)
        for (int x = 0; x < p->w / 2; x++)
          work (y, x);
    }
}
