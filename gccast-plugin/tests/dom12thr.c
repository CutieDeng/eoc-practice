/* GCC 12 DOM jump threading with evrp ranges: the dominator chain of the
   threaded block bounds a later condition (k <= 3 decides k > 5) */
extern int g (int);

int f_gt (int k)
{
  int r;
  if (k > 3)
    r = g (1);
  else
    r = g (2);
  if (k > 5)
    r += g (3);
  return r;
}

int f_uns (unsigned u)
{
  int r;
  if (u < 10)
    r = g (4);
  else
    r = g (5);
  if (u > 20)
    r += g (6);
  return r;
}

int f_eq (int k)
{
  int r;
  if (k >= 100)
    r = g (7);
  else
    r = g (8);
  if (k == 50)
    r += g (9);
  return r;
}
