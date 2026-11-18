
;; Function two (two, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

struct N * two (struct N * a, struct N * b)
{
  struct N * t;
  struct N head;
  struct N * D.4505;
  struct N * iftmp.0;

  t = &head;
  goto <D.4474>;
  <D.4475>:
  _1 = cmp (a, b);
  if (_1 <= 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  t->next = a;
  t = t->next;
  a = a->next;
  goto <D.4500>;
  <D.4499>:
  t->next = b;
  t = t->next;
  b = b->next;
  <D.4500>:
  <D.4474>:
  _2 = a != 0B;
  _3 = b != 0B;
  _4 = _2 & _3;
  if (_4 != 0) goto <D.4475>; else goto <D.4473>;
  <D.4473>:
  if (a != 0B) goto <D.4502>; else goto <D.4503>;
  <D.4502>:
  iftmp.0 = a;
  goto <D.4504>;
  <D.4503>:
  iftmp.0 = b;
  <D.4504>:
  t->next = iftmp.0;
  D.4505 = head.next;
  goto <D.4507>;
  <D.4507>:
  head = {CLOBBER(eos)};
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function three (three, funcdef_no=1, decl_uid=4478, cgraph_uid=2, symbol_order=1)

int three (int * p, int n)
{
  int s;
  int i;
  int D.4514;

  i = 0;
  s = 0;
  goto <D.4483>;
  <D.4484>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 > 10) goto <D.4508>; else goto <D.4509>;
  <D.4508>:
  s = s + 2;
  i = i + 2;
  goto <D.4510>;
  <D.4509>:
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  if (_8 < 0) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  s = s + -1;
  i = i + 3;
  goto <D.4513>;
  <D.4512>:
  _9 = (long unsigned int) i;
  _10 = _9 * 4;
  _11 = p + _10;
  _12 = *_11;
  s = s + _12;
  i = i + 1;
  <D.4513>:
  <D.4510>:
  <D.4483>:
  if (i < n) goto <D.4484>; else goto <D.4482>;
  <D.4482>:
  D.4514 = s;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function entries (entries, funcdef_no=2, decl_uid=4490, cgraph_uid=3, symbol_order=2)

int entries (int * p, int n, int c, int a, int b)
{
  int s;
  int i;
  int D.4518;

  i = a;
  s = 0;
  if (c != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  i = b;
  <D.4517>:
  goto <D.4495>;
  <D.4496>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.4495>:
  if (i < n) goto <D.4496>; else goto <D.4494>;
  <D.4494>:
  D.4518 = s;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


