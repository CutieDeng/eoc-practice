/* inferred nonnull pointers (the ranger's infer oracle, GCC >= 13;
   non_null_ref / EVRP in GCC 12) */

/* a dereference before the loop makes the test inside it true */
int nn_pre (int *p, int n)
{
  int s = *p;
  for (int i = 0; i < n; i++)
    if (p)
      s += i;
  return s;
}

/* the address of a dereferenced pointer as an integer */
unsigned long nn_cast (int *p, int n)
{
  int x = *p;
  unsigned long u = (unsigned long) p;
  return u + x + n;
}

/* a store, then a test of the same pointer */
int nn_store (int *p, int v)
{
  *p = v;
  return p == 0;
}

/* a pointer loaded in a loop, dereferenced, then tested */
int nn_loop (int **pp, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      int *p = pp[i];
      s += *p;
      if (p != 0)
	s++;
    }
  return s;
}
