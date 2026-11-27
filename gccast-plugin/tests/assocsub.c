/* fold-const's associate block on MINUS_EXPR: number_of_iterations_ne
   computes (unsigned) end - (unsigned) (start + 1) for the exit test
   start + 1 != end; split_tree negates the second operand, so the parts
   are the variables end and -start and the negated literal 1, and the
   result keeps the subtraction: ((unsigned) end - (unsigned) start) - 1.
   ivopts' cand_value_at then drops the "- 1" for a use after the
   increment, giving the bound base + (sizetype) (end - start).  */
extern char *buf;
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
