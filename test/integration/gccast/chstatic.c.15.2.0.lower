
;; Function half (half, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

struct S * half (struct S * slist)
{
  struct S * right;
  struct S * D.4474;

  if (slist == 0B) goto <D.4472>; else goto <D.4473>;
  <D.4472>:
  D.4474 = slist;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4480>;
  <D.4473>:
  right = slist->next;
  if (right == 0B) goto <D.4475>; else goto <D.4476>;
  <D.4475>:
  D.4474 = slist;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4480>;
  <D.4476>:
  goto <D.4469>;
  <D.4470>:
  if (right == 0B) goto <D.4468>; else goto <D.4477>;
  <D.4477>:
  right = right->next;
  if (right == 0B) goto <D.4468>; else goto <D.4478>;
  <D.4478>:
  slist = slist->next;
  <D.4469>:
  if (right != 0B) goto <D.4479>; else goto <D.4468>;
  <D.4479>:
  right = right->next;
  if (right != 0B) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  D.4474 = slist;
  goto <D.4480>;
  <D.4480>:
  return D.4474;
}


