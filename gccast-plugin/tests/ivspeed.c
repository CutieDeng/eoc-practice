/* ivopts' data->speed = optimize_loop_for_speed_p: a loop whose header is
   not maybe-hot (main, executed once, with a header count below 2/3 of
   the entry count: a loop with several exits) is optimized for size, so the
   setup costs are not divided by the average iteration count and the
   size costs apply; an exit test is then kept rather than eliminated */
#include <stdlib.h>
extern int get (int);
extern void put (int);

int hot_loop (int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += get (i);
  return s;
}

int main (int argc, char **argv)
{
  int n = atoi (argv[1]);
  int err = 0;
  if (argc < 2)
    return 1;
  if (get (-1) < 0)
    return 2;
  if (get (-2) < 0)
    return 3;
  if (get (-3) < 0)
    return 4;
  for (int i = 0; i < n; i++)
    {
      err = get (i);
      if (err < 0)
        goto fail;
      err = get (i + 1);
      if (err < 0)
        goto fail;
      while ((err = get (i + 2)) >= 0)
        put (err);
      if (err == -35)
        continue;
      else if (err == -541478725)
        break;
      else if (err < 0)
        goto fail;
    }
  return 0;
fail:
  put (err);
  return 1;
}
