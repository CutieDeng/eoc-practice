
;; Function del (del, funcdef_no=0, decl_uid=3615, cgraph_uid=1, symbol_order=0)

struct S * del (struct S * head, void (*<Te0>) (void *) f)
{
  struct S * n;
  static const char __func__[4] = "del";
  struct S * D.3625;

  _1 = f == 0B;
  _2 = (long int) _1;
  _3 = __builtin_expect (_2, 0);
  if (_3 != 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  __assert_rtn (&__func__, "uselist.c", 13, "f");
  <D.3624>:
  goto <D.3620>;
  <D.3621>:
  n = head->next;
  f (head);
  head = n;
  <D.3620>:
  if (head != 0B) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  D.3625 = 0B;
  goto <D.3626>;
  <D.3626>:
  return D.3625;
}


