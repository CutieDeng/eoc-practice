/* Splitting an edge out of a GIMPLE_SWITCH (gimple_split_edge ->
   gimple_redirect_edge_and_branch) gives the new block a label
   (gimple_block_label) and moves the cases of the old destination to it.
   Case 2 leads straight to the inner loop's header once the empty block
   of j = 0 is gone; create_preheader splits that edge, so case 2 must
   name the preheader's new label.  */
extern int get (void);
extern void use (int);

int f (int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    switch (get ())
      {
      case 1:
        s += 1;
        break;
      case 2:
        for (int j = 0; j < i; j++)
          use (j);
        break;
      case 3:
        s -= 2;
        break;
      default:
        continue;
      }
  return s;
}
