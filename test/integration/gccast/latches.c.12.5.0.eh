
;; Function two (two, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

struct N * two (struct N * a, struct N * b)
{
  struct N * t;
  struct N head;
  struct N * D.3649;
  struct N * iftmp.0;

  t = &head;
  goto <D.3617>;
  <D.3618>:
  _1 = cmp (a, b);
  if (_1 <= 0) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  t->next = a;
  t = t->next;
  a = a->next;
  goto <D.3643>;
  <D.3642>:
  t->next = b;
  t = t->next;
  b = b->next;
  <D.3643>:
  <D.3617>:
  if (a != 0B) goto <D.3644>; else goto <D.3616>;
  <D.3644>:
  if (b != 0B) goto <D.3618>; else goto <D.3616>;
  <D.3616>:
  if (a != 0B) goto <D.3646>; else goto <D.3647>;
  <D.3646>:
  iftmp.0 = a;
  goto <D.3648>;
  <D.3647>:
  iftmp.0 = b;
  <D.3648>:
  t->next = iftmp.0;
  D.3649 = head.next;
  goto <D.3651>;
  <D.3651>:
  head = {CLOBBER(eol)};
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function three (three, funcdef_no=1, decl_uid=3621, cgraph_uid=2, symbol_order=1)

int three (int * p, int n)
{
  int s;
  int i;
  int D.3658;

  i = 0;
  s = 0;
  goto <D.3626>;
  <D.3627>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 > 10) goto <D.3652>; else goto <D.3653>;
  <D.3652>:
  s = s + 2;
  i = i + 2;
  goto <D.3654>;
  <D.3653>:
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  if (_8 < 0) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  s = s + -1;
  i = i + 3;
  goto <D.3657>;
  <D.3656>:
  _9 = (long unsigned int) i;
  _10 = _9 * 4;
  _11 = p + _10;
  _12 = *_11;
  s = s + _12;
  i = i + 1;
  <D.3657>:
  <D.3654>:
  <D.3626>:
  if (i < n) goto <D.3627>; else goto <D.3625>;
  <D.3625>:
  D.3658 = s;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function entries (entries, funcdef_no=2, decl_uid=3633, cgraph_uid=3, symbol_order=2)

int entries (int * p, int n, int c, int a, int b)
{
  int s;
  int i;
  int D.3662;

  i = a;
  s = 0;
  if (c != 0) goto <D.3660>; else goto <D.3661>;
  <D.3660>:
  i = b;
  <D.3661>:
  goto <D.3638>;
  <D.3639>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.3638>:
  if (i < n) goto <D.3639>; else goto <D.3637>;
  <D.3637>:
  D.3662 = s;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}


