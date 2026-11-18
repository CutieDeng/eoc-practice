/* A loop deleted early (the bound folds to 0 in ccp1) still occupies its
   slot in the function's loop array: number_of_loops stays 2, so
   pass_tree_loop's gate (number_of_loops > 1) holds and the loop pipeline
   runs and dumps the loopless function.  */
extern int g (int);

int dead_loop (int k)
{
  int s = 0;
  int n = 0;
  for (int i = 0; i < n; i++)
    s += g (i);
  return s + k;
}

int no_loop (int k)
{
  return g (k) + 1;
}
