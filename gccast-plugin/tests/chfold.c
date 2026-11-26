/* do_rpo_vn over the header copied by ch2: eliminate folds a statement
   whose uses were replaced (fold_stmt with follow_all_ssa_edges).  In the
   copy i is 0, so the offset of list + i * 8 is 0.  GCC 12.5 has no
   available leader for list (defined before the region) and folds
   _p = list + 0 to the copy _p = list; GCC 15.2 removes the statement and
   uses list directly.  */
extern char **get_list (void);
extern void use (char *);

int walk (void)
{
  char **list = get_list ();
  int i;
  if (!list)
    return 0;
  for (i = 0; list[i]; i++)
    use (list[i]);
  return i;
}
