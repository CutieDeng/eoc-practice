
;; Function err_text (err_text, funcdef_no=0, decl_uid=4472, cgraph_uid=1, symbol_order=0)

const char * err_text (int err)
{
  char D.4474[64];
  const char * D.4500;

  D.4474 = {};
  D.4500 = fmt_err (&D.4474, 64, err);
  goto <D.4502>;
  <D.4502>:
  D.4474 = {CLOBBER(eos)};
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function sum_pair (sum_pair, funcdef_no=1, decl_uid=4476, cgraph_uid=2, symbol_order=1)

int sum_pair (int x)
{
  struct pair D.4479 = {.a=x, .b=x + 1};
  struct pair p;
  int D.4503;

  p.a = x;
  _1 = x + 1;
  p.b = _1;
  D.4503 = use_pp (&p, 0B);
  goto <D.4505>;
  <D.4505>:
  p = {CLOBBER(eos)};
  D.4479 = {CLOBBER(eos)};
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function scalar_lit (scalar_lit, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

int scalar_lit (int x)
{
  int D.4483 = 3;
  int D.4506;

  D.4506 = x + 3;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function pair_call (pair_call, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

int pair_call (int x)
{
  struct pair D.4488;
  struct pair D.4487;
  int D.4508;

  D.4487.a = x;
  D.4487.b = 2;
  D.4488 = {};
  D.4508 = use_pp (&D.4487, &D.4488);
  goto <D.4510>;
  <D.4510>:
  D.4487 = {CLOBBER(eos)};
  D.4488 = {CLOBBER(eos)};
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function loop_lit (loop_lit, funcdef_no=4, decl_uid=4490, cgraph_uid=5, symbol_order=4)

long int loop_lit (int n)
{
  char D.4494[16];
  int i;
  long int t;
  long int D.4512;
  char D.4511;

  t = 0;
  i = 0;
  goto <D.4498>;
  <D.4497>:
  D.4494 = {};
  _1 = fmt_err (&D.4494, 16, i);
  D.4511 = *_1;
  _2 = (long int) D.4511;
  t = t + _2;
  D.4494 = {CLOBBER(eos)};
  i = i + 1;
  <D.4498>:
  if (i < n) goto <D.4497>; else goto <D.4495>;
  <D.4495>:
  D.4512 = t;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}


