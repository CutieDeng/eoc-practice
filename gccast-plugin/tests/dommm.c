/* DOM's avail_exprs_stack::simplify_binary_operation for a MIN / MAX
   just entered into the table: GCC 15 looks up rhs1 <= rhs2 and
   rhs1 >= rhs2 (operands in tree_swap_operands_p order) among the
   recorded conditions; after the true edge of x <= y, MIN (x, y) is x
   (f1) and MAX (x, y) is y (f3); after x >= y, MIN (x, y) is y (f2).
   GCC 12 only knows MIN / MAX of operands recorded equal, so the
   expressions stay.  */
extern int a (void);
extern int b (void);
extern void use (int);

int f1 (void)
{
  int x = a (), y = b ();
  if (x <= y)
    {
      use (x < y ? x : y);
      return 1;
    }
  return 0;
}

int f2 (void)
{
  int x = a (), y = b ();
  if (x >= y)
    {
      use (x < y ? x : y);
      return 1;
    }
  return 0;
}

int f3 (void)
{
  int x = a (), y = b ();
  if (x <= y)
    {
      use (x > y ? x : y);
      return 1;
    }
  return 0;
}
