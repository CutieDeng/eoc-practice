/* forward_propagate_addr_expr_1 with a non-invariant address (&a[i]):
   a zero-offset dereference takes a[i] with the base as MEM[(T *)&a] */
extern void use (const void *);
extern void usei (int);
struct E { int k; const char *a; };

int f_find (int key, struct E *tab_out)
{
  struct E tab[4];
  for (int j = 0; j < 4; j++)
    {
      tab[j].k = j * 3;
      tab[j].a = 0;
    }
  use (tab);
  for (int i = 0; i < 4; i++)
    {
      struct E *e = &tab[i];
      if (e->k == key)
        {
          *tab_out = *e;
          return i;
        }
    }
  return -1;
}

void f_store (int i, int x)
{
  int v[8];
  int *p = &v[i & 7];
  *p = x;
  use (v);
}
