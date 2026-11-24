/* `(uintptr_t) &sym != 0' (Darwin's __darwin_check_fd_set): the address
   of a symbol that is not weak (or is comdat) is nonzero under
   -fdelete-null-pointer-checks (symtab_node::nonzero_address), so is a
   function-local object; an undefined weak symbol may be NULL, and CCP
   knows no low bits of a function address (aarch64 keeps the
   pointer-to-member virtual bit in the delta, so get_object_alignment
   gives a function one byte).  (A weak definition in this unit is
   interposable, which local-pure-const and modref honour; not covered.)  GCC 12.5 folds through
   (cmp (convert? addr@0) integer_zerop) and tree_single_nonzero_warnv_p
   (in forwprop), GCC 15.2 through (cmp (nop_convert? @0) integer_zerop)
   and tree_expr_nonzero_p (already in ccp).  */
typedef unsigned long uptr;
extern int strong_fn (int);
extern int weak_fn (int) __attribute__ ((weak));
extern int strong_var;
extern int weak_var __attribute__ ((weak));
extern void sink (int *);

int a_strong (int a)
{
  if ((uptr) &strong_fn != 0)
    return strong_fn (a);
  return 1;
}

int a_weak (int a)
{
  if ((uptr) &weak_fn != 0)
    return weak_fn (a);
  return 1;
}

int a_svar (void)
{
  if ((uptr) &strong_var == 0)
    return 0;
  return strong_var;
}

int a_wvar (void)
{
  if ((uptr) &weak_var == 0)
    return 0;
  return weak_var;
}

int a_local (int a)
{
  int loc = a;
  sink (&loc);
  if ((uptr) &loc != 0)
    return loc;
  return -1;
}
