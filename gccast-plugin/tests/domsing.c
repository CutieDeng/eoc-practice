/* DOM's test_for_singularity (12.5 and 15.2 alike): after the false
   edge of r < 0, r >= 0 is recorded true, so r <= 0 has one true value
   and becomes r == 0 (le); after x > 5 fails, x <= 5 is recorded and
   x >= 5 becomes x == 5 (ge); x < 4 is taken as x <= 3 and, with
   x >= 3 recorded, becomes x == 3 (lt); a comparison assigned to a
   variable is rewritten the same way (asg).  */
extern int get (void);
extern void say (int);
extern int keep (_Bool);

int le (void)
{
  int r = get ();
  if (r < 0)
    {
      say (r);
      return r;
    }
  if (r <= 0)
    {
      say (0);
      return -1;
    }
  return 0;
}

int ge (int x)
{
  if (x > 5)
    {
      say (x);
      return 1;
    }
  if (x >= 5)
    say (5);
  return 0;
}

int lt (int x)
{
  if (x < 3)
    {
      say (x);
      return 1;
    }
  if (x < 4)
    say (3);
  return 0;
}

int asg (int r)
{
  if (r < 0)
    {
      say (r);
      return 2;
    }
  _Bool z = r <= 0;
  return keep (z);
}
