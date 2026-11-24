/* Predicates from a loop exit on (have_v | have_a) != 0 and threading
   through flag PHIs.  GCC 15's insert_predicates_for_cond records
   have_v == 0 and have_a == 0 on the exit edge of `while (have_v |
   have_a)' (and (A CMP B) != 0 through the comparison), so fre1 removes
   the later `if (have_v)' tests; GCC 12 records only the condition and
   its inverse.  In GCC >= 14 x | C folds to C when get_nonzero_bits (x)
   & ~C == 0, which lets the DOM threader resolve `_30 = have_v | have_a'
   on the path where have_a is 1 without asking the ranger (so no global
   range is exported for the flag PHI).  GCC 12's dom3 threads into the
   loop through its preheader: on the path where have_a is 1, the
   copy-propagated `1 | have_v' has the singleton range [1, 1]
   (dom_jt_simplifier::simplify of an assignment:
   extract_range_from_stmt), so the loop entry test is known.  */
extern int pick_v (void), pick_a (void);
extern void add_v (void), add_a (void), open_v (void), open_a (void);
extern void fin (int);

int run (int vc, int ac)
{
  int have_v = 0, have_a = 0;
  if (vc)
    {
      add_v ();
      have_v = 1;
    }
  if (ac)
    {
      add_a ();
      have_a = 1;
    }
  if (have_v)
    open_v ();
  if (have_a)
    open_a ();
  while (have_v | have_a)
    {
      if (have_v)
        have_v = pick_v ();
      else
        have_a = pick_a ();
    }
  if (have_v)
    fin (1);
  if (have_a)
    fin (2);
  return 0;
}

