
;; Function cold_loop (cold_loop, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

__attribute__((cold))
int cold_loop (int n)
{
  int i;
  int s;
  int D.4511;
  int D.4510;

  s = 0;
  i = 0;
  goto <D.4473>;
  <D.4472>:
  D.4510 = get (i);
  s = D.4510 + s;
  i = i + 1;
  <D.4473>:
  if (i < n) goto <D.4472>; else goto <D.4470>;
  <D.4470>:
  D.4511 = s;
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}



;; Function cold_const (cold_const, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

__attribute__((cold))
int cold_const ()
{
  int i;
  int s;
  int D.4514;
  int D.4513;

  s = 0;
  i = 0;
  goto <D.4482>;
  <D.4481>:
  D.4513 = get (i);
  s = D.4513 + s;
  i = i + 1;
  <D.4482>:
  if (i <= 9) goto <D.4481>; else goto <D.4479>;
  <D.4479>:
  D.4514 = s;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function cold_guard (cold_guard, funcdef_no=2, decl_uid=4484, cgraph_uid=3, symbol_order=2)

__attribute__((cold))
void cold_guard (int n)
{
  int i;

  if (n <= 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4518>;
  <D.4517>:
  i = 0;
  goto <D.4490>;
  <D.4489>:
  _1 = get (i);
  put (_1);
  i = i + 1;
  <D.4490>:
  if (i < n) goto <D.4489>; else goto <D.4487>;
  <D.4487>:
  <D.4518>:
  return;
}



;; Function cold_inv (cold_inv, funcdef_no=3, decl_uid=4493, cgraph_uid=4, symbol_order=3)

__attribute__((cold))
void cold_inv (int n, int m)
{
  int i;

  i = 0;
  goto <D.4499>;
  <D.4498>:
  put (i);
  i = i + 1;
  <D.4499>:
  if (i < n) goto <D.4519>; else goto <D.4496>;
  <D.4519>:
  if (m > 3) goto <D.4498>; else goto <D.4496>;
  <D.4496>:
  return;
}



;; Function hot_loop (hot_loop, funcdef_no=4, decl_uid=4501, cgraph_uid=5, symbol_order=4)

int hot_loop (int n)
{
  int i;
  int s;
  int D.4521;
  int D.4520;

  s = 0;
  i = 0;
  goto <D.4508>;
  <D.4507>:
  D.4520 = get (i);
  s = D.4520 + s;
  i = i + 1;
  <D.4508>:
  if (i < n) goto <D.4507>; else goto <D.4505>;
  <D.4505>:
  D.4521 = s;
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}


