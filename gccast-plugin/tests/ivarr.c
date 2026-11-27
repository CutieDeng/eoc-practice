/* An address IV over a global array.  GCC 15's alloc_iv lowers the base
   (unsigned long) &buf[start] through an affine combination with the
   elements &buf and (unsigned long) start; aff_combination_to_tree adds
   them with fold_build2, and tree_swap_operands_p moves &buf second
   because build_fold_addr_expr marks the address of an external variable
   TREE_CONSTANT: the base is (unsigned long) start + (unsigned long) &buf.
   GCC 12 keeps &buf + (sizetype) start; its forwprop4 visits that
   POINTER_PLUS_EXPR (invariant first operand, variable offset), runs
   fold_stmt_inplace and update_stmt, which relinks the use of _21 ahead
   of the one dom3 propagated into _23; modref2 walks the uses in that
   order.  */
extern char buf[];
extern int upper (int);
extern void mark (int, int);

int flip (int start, int end)
{
  if (start == end)
    return 0;
  if (start > end)
    {
      int t = start;
      start = end;
      end = t;
    }
  mark (start, end);
  for (; start != end; start++)
    if (upper (buf[start]))
      buf[start] = buf[start] + 32;
  return 0;
}
