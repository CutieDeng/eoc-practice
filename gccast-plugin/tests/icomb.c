/* pass_tree_ifcombine: and / or of two adjacent conditions with a common
   then or else block (maybe_fold_and_comparisons, else the
   non-short-circuit n1 | n2 / n1 & n2 form).  The conditions are separate
   statements: the front end already combines a source-level && / ||.  */
extern int get (void);
extern void hit (int);

int or_two_eq (int e)
{
  if (e == -35)
    return 0;
  else if (e == -541478725)
    return 0;
  hit (e);
  return e;
}

int and_range (int x)
{
  if (x > 3)
    if (x < 10)
      hit (x);
  return x;
}

int and_fold (int x)
{
  if (x >= 5)
    if (x <= 5)
      hit (x);
  return x;
}

int and_empty (int x)
{
  if (x > 10)
    if (x < 3)
      hit (x);
  return x;
}

int same_ops (int a, int b)
{
  if (a < b)
    hit (a);
  else if (a == b)
    hit (a);
  return a;
}

int ne_le (int x)
{
  if (x != 7)
    if (x <= 7)
      hit (x);
  return x;
}

int with_stmt (int x, int y)
{
  if (x > 0)
    {
      int z = y * 3;
      if (z > 4)
        hit (z);
    }
  return x;
}

int undef_phi (int x, int y)
{
  int d;
  if (y)
    d = get ();
  if (x > 0)
    if (d != 0)
      hit (x);
  return x;
}

int or_fold (int x)
{
  if (x < 5)
    return 0;
  else if (x == 5)
    return 0;
  hit (x);
  return x;
}
