/* Loop header copying (GCC 15): static_loop_exit asks a path range query
   over the preheader's source, the header and the copied blocks; the
   entry value of RIGHT is known non-null from the dominating test, so the
   copied `if (right != 0B)' is the peeled conditional made constant and
   the region value numbering removes it.  */
typedef struct S { struct S *next; } S;

S *
half (S *slist)
{
  S *right;
  if (!slist)
    return slist;
  right = slist->next;
  if (!right)
    return slist;
  while (right && (right = right->next))
    {
      if (!right || !(right = right->next))
        break;
      slist = slist->next;
    }
  return slist;
}
