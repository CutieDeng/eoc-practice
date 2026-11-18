/* loop_optimizer_init's make_forwarder_block (cfghooks.cc,
   gimple_make_forwarder_block): disambiguate_multiple_latches merges the
   latch edges of a loop whose branches both go back to the header
   (merge_latch_edges: the old header keeps the latch edges and its PHIs
   with new results, a new block takes the statements and becomes the
   header); a loop entered from two blocks gets its forwarder from
   cleanup_tree_cfg_noloop (make_forwarder_block (header,
   mfb_keep_latches), no dump message), and loop_optimizer_init's
   create_preheader makes one the same way after mergephi removed it.  */
struct N { struct N *next; int v; };
extern int cmp (struct N *, struct N *);

struct N *two (struct N *a, struct N *b)
{
  struct N head, *t = &head;
  while (a && b)
    {
      if (cmp (a, b) <= 0)
        { t = t->next = a; a = a->next; }
      else
        { t = t->next = b; b = b->next; }
    }
  t->next = a ? a : b;
  return head.next;
}

int three (int *p, int n)
{
  int i = 0, s = 0;
  while (i < n)
    {
      if (p[i] > 10)
        { s += 2; i += 2; }
      else if (p[i] < 0)
        { s -= 1; i += 3; }
      else
        { s += p[i]; i++; }
    }
  return s;
}

/* The entry values are parameters: with constants, phiopt's
   match_simplify_replacement (not ported) builds and discards a sequence,
   which reorders the SSA free list.  */
int entries (int *p, int n, int c, int a, int b)
{
  int i = a, s = 0;
  if (c)
    i = b;
  while (i < n)
    {
      s += p[i];
      i++;
    }
  return s;
}

