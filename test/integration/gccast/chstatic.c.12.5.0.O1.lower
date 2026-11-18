
;; Function half (half, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

struct S * half (struct S * slist)
{
  struct S * right;
  struct S * D.3617;

  if (slist == 0B) goto <D.3615>; else goto <D.3616>;
  <D.3615>:
  D.3617 = slist;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3623>;
  <D.3616>:
  right = slist->next;
  if (right == 0B) goto <D.3618>; else goto <D.3619>;
  <D.3618>:
  D.3617 = slist;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3623>;
  <D.3619>:
  goto <D.3612>;
  <D.3613>:
  if (right == 0B) goto <D.3611>; else goto <D.3620>;
  <D.3620>:
  right = right->next;
  if (right == 0B) goto <D.3611>; else goto <D.3621>;
  <D.3621>:
  slist = slist->next;
  <D.3612>:
  if (right != 0B) goto <D.3622>; else goto <D.3611>;
  <D.3622>:
  right = right->next;
  if (right != 0B) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  D.3617 = slist;
  goto <D.3623>;
  <D.3623>:
  return D.3617;
}


