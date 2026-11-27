/* modref's parm_map_for_ptr on an integer call argument:
   points_to_local_or_readonly_memory_p asks ptr_deref_may_alias_global_p,
   which reads SSA_NAME_PTR_INFO; for a non-pointer name that is the
   range info storage (the same union), whose leading 16-bit precision is
   read as pt_solution's bitfields.  For an int (precision 32, bit 5)
   GCC 12 sees vars_contains_nonlocal (Parm map -1), GCC 15, which
   inserted const_pool as bit 5, sees nothing global (Parm map -5).  */
extern int sink (int);

static void __attribute__ ((noinline)) show (int *p, int n)
{
  for (int i = 0; i < n; i++)
    sink (p[i]);
}

int run (int *p, int n)
{
  int k = 0;
  while (n > 0 && sink (k))
    {
      k++;
      n--;
    }
  show (p, k);
  return k;
}

/* n & 255 has range info in both versions (CCP's nonzero bits): GCC 12
   reads bit 5 as vars_contains_nonlocal (-1), GCC 15 as const_pool
   (-5).  */
int low (int *p, int n)
{
  show (p, n & 255);
  return n;
}
