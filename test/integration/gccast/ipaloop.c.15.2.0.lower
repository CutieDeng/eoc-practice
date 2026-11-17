
;; Function find (find, funcdef_no=0, decl_uid=4475, cgraph_uid=1, symbol_order=0)

void * find (struct L * l, void * (*<T67e>) (struct L *, void *) f, void * d)
{
  static const char __func__[5] = "find";
  void * r;
  void * D.4515;

  r = 0B;
  _1 = f == 0B;
  _2 = (long int) _1;
  _3 = __builtin_expect (_2, 0);
  if (_3 != 0) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  fail (&__func__, "ipaloop.c", 17, "f");
  <D.4512>:
  goto <D.4482>;
  <D.4481>:
  r = f (l, d);
  if (r != 0B) goto <D.4513>; else goto <D.4514>;
  <D.4513>:
  goto <D.4479>;
  <D.4514>:
  l = l->next;
  <D.4482>:
  if (l != 0B) goto <D.4481>; else goto <D.4479>;
  <D.4479>:
  D.4515 = r;
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function concat (concat, funcdef_no=1, decl_uid=4485, cgraph_uid=2, symbol_order=1)

struct L * concat (struct L * head, struct L * tail)
{
  struct L * last;
  struct L * D.4519;

  if (head == 0B) goto <D.4517>; else goto <D.4518>;
  <D.4517>:
  D.4519 = tail;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4520>;
  <D.4518>:
  last = head;
  goto <D.4489>;
  <D.4490>:
  last = last->next;
  <D.4489>:
  _1 = last->next;
  if (_1 != 0B) goto <D.4490>; else goto <D.4488>;
  <D.4488>:
  last->next = tail;
  D.4519 = head;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function each (each, funcdef_no=2, decl_uid=4494, cgraph_uid=3, symbol_order=2)

void * each (struct L * l, void * (*<T67e>) (struct L *, void *) f, void * d)
{
  struct L * next;
  static const char __func__[5] = "each";
  void * r;
  void * D.4525;

  r = 0B;
  _1 = f == 0B;
  _2 = (long int) _1;
  _3 = __builtin_expect (_2, 0);
  if (_3 != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  fail (&__func__, "ipaloop.c", 44, "f");
  <D.4522>:
  goto <D.4500>;
  <D.4501>:
  next = l->next;
  r = f (l, d);
  if (r != 0B) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  goto <D.4499>;
  <D.4524>:
  l = next;
  <D.4500>:
  if (l != 0B) goto <D.4501>; else goto <D.4499>;
  <D.4499>:
  D.4525 = r;
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function count (count, funcdef_no=3, decl_uid=4503, cgraph_uid=4, symbol_order=3)

int count (struct L * l)
{
  int n;
  int D.4527;

  n = 0;
  goto <D.4509>;
  <D.4508>:
  n = n + 1;
  l = l->next;
  <D.4509>:
  if (l != 0B) goto <D.4508>; else goto <D.4506>;
  <D.4506>:
  D.4527 = n;
  goto <D.4528>;
  <D.4528>:
  return D.4527;
}


