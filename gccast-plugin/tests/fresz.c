/* FRE across a store through a pointer: the store to p->idx (offset 36)
   cannot alias the 8-byte local pointer variable p, whose address
   escapes (indirect_ref_may_alias_decl_p's extent check), so the
   reload of p and of p->idx after the store are redundant (the latter
   takes the stored value).  -O1 has no TBAA.  */
struct pk { long a, b, c; void *d; int size; int idx; };
extern struct pk *pk_alloc (void);
extern void pk_free (struct pk **);
extern void pk_use (struct pk *, int);

int reuse (int v)
{
  struct pk *p = pk_alloc ();
  p->idx = v;
  pk_use (p, p->idx);
  pk_free (&p);
  return 0;
}

int reuse_mapped (int *map, int n)
{
  struct pk *p = pk_alloc ();
  int k = p->idx;
  if (k >= n || map[k] < 0)
    {
      pk_free (&p);
      return -1;
    }
  p->idx = map[k];
  pk_use (p, p->idx);
  pk_free (&p);
  return 0;
}
