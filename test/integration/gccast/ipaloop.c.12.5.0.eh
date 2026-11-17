
;; Function find (find, funcdef_no=0, decl_uid=3618, cgraph_uid=1, symbol_order=0)

void * find (struct L * l, void * (*<T5b7>) (struct L *, void *) f, void * d)
{
  static const char __func__[5] = "find";
  void * r;
  void * D.3658;

  r = 0B;
  _1 = f == 0B;
  _2 = (long int) _1;
  _3 = __builtin_expect (_2, 0);
  if (_3 != 0) goto <D.3654>; else goto <D.3655>;
  <D.3654>:
  fail (&__func__, "ipaloop.c", 17, "f");
  <D.3655>:
  goto <D.3625>;
  <D.3624>:
  r = f (l, d);
  if (r != 0B) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  goto <D.3622>;
  <D.3657>:
  l = l->next;
  <D.3625>:
  if (l != 0B) goto <D.3624>; else goto <D.3622>;
  <D.3622>:
  D.3658 = r;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function concat (concat, funcdef_no=1, decl_uid=3628, cgraph_uid=2, symbol_order=1)

struct L * concat (struct L * head, struct L * tail)
{
  struct L * last;
  struct L * D.3662;

  if (head == 0B) goto <D.3660>; else goto <D.3661>;
  <D.3660>:
  D.3662 = tail;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3663>;
  <D.3661>:
  last = head;
  goto <D.3632>;
  <D.3633>:
  last = last->next;
  <D.3632>:
  _1 = last->next;
  if (_1 != 0B) goto <D.3633>; else goto <D.3631>;
  <D.3631>:
  last->next = tail;
  D.3662 = head;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function each (each, funcdef_no=2, decl_uid=3637, cgraph_uid=3, symbol_order=2)

void * each (struct L * l, void * (*<T5b7>) (struct L *, void *) f, void * d)
{
  struct L * next;
  static const char __func__[5] = "each";
  void * r;
  void * D.3668;

  r = 0B;
  _1 = f == 0B;
  _2 = (long int) _1;
  _3 = __builtin_expect (_2, 0);
  if (_3 != 0) goto <D.3664>; else goto <D.3665>;
  <D.3664>:
  fail (&__func__, "ipaloop.c", 44, "f");
  <D.3665>:
  goto <D.3643>;
  <D.3644>:
  next = l->next;
  r = f (l, d);
  if (r != 0B) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  goto <D.3642>;
  <D.3667>:
  l = next;
  <D.3643>:
  if (l != 0B) goto <D.3644>; else goto <D.3642>;
  <D.3642>:
  D.3668 = r;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function count (count, funcdef_no=3, decl_uid=3646, cgraph_uid=4, symbol_order=3)

int count (struct L * l)
{
  int n;
  int D.3670;

  n = 0;
  goto <D.3652>;
  <D.3651>:
  n = n + 1;
  l = l->next;
  <D.3652>:
  if (l != 0B) goto <D.3651>; else goto <D.3649>;
  <D.3649>:
  D.3670 = n;
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}


