
;; Function d1 (d1, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

int d1 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.4508;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4478>;
  <D.4477>:
  j = 0;
  goto <D.4476>;
  <D.4475>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.4476>:
  if (j < m) goto <D.4475>; else goto <D.4473>;
  <D.4473>:
  i = i + 1;
  <D.4478>:
  if (i < n) goto <D.4477>; else goto <D.4471>;
  <D.4471>:
  D.4508 = s;
  goto <D.4510>;
  <D.4510>:
  s = {CLOBBER(eos)};
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function d2 (d2, funcdef_no=1, decl_uid=4481, cgraph_uid=2, symbol_order=1)

int d2 (int n, int f)
{
  int i;
  int c;
  int * ps;
  int s;
  int D.4515;

  s = 0;
  ps = &s;
  c = 0;
  if (f != 0) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  c = 0;
  <D.4512>:
  if (c != 0) goto <D.4513>; else goto <D.4514>;
  <D.4513>:
  g (1);
  <D.4514>:
  i = 0;
  goto <D.4490>;
  <D.4489>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.4490>:
  if (i < n) goto <D.4489>; else goto <D.4487>;
  <D.4487>:
  D.4515 = s;
  goto <D.4517>;
  <D.4517>:
  s = {CLOBBER(eos)};
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function d3 (d3, funcdef_no=2, decl_uid=4493, cgraph_uid=3, symbol_order=2)

int d3 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.4518;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4502>;
  <D.4501>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.4502>:
  if (i < n) goto <D.4501>; else goto <D.4499>;
  <D.4499>:
  j = 0;
  goto <D.4506>;
  <D.4505>:
  _3 = *ps;
  _4 = j + _3;
  *ps = _4;
  j = j + 1;
  <D.4506>:
  if (j < m) goto <D.4505>; else goto <D.4503>;
  <D.4503>:
  D.4518 = s;
  goto <D.4520>;
  <D.4520>:
  s = {CLOBBER(eos)};
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


