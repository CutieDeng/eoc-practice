
;; Function err_text (err_text, funcdef_no=0, decl_uid=3615, cgraph_uid=1, symbol_order=0)

const char * err_text (int err)
{
  char D.3617[64];
  const char * D.3643;

  D.3617 = {};
  D.3643 = fmt_err (&D.3617, 64, err);
  goto <D.3645>;
  <D.3645>:
  D.3617 = {CLOBBER(eol)};
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function sum_pair (sum_pair, funcdef_no=1, decl_uid=3619, cgraph_uid=2, symbol_order=1)

int sum_pair (int x)
{
  struct pair D.3622 = {.a=x, .b=x + 1};
  struct pair p;
  int D.3646;

  p.a = x;
  _1 = x + 1;
  p.b = _1;
  D.3646 = use_pp (&p, 0B);
  goto <D.3648>;
  <D.3648>:
  p = {CLOBBER(eol)};
  D.3622 = {CLOBBER(eol)};
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function scalar_lit (scalar_lit, funcdef_no=2, decl_uid=3624, cgraph_uid=3, symbol_order=2)

int scalar_lit (int x)
{
  int D.3626 = 3;
  int D.3649;

  D.3649 = x + 3;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function pair_call (pair_call, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

int pair_call (int x)
{
  struct pair D.3631;
  struct pair D.3630;
  int D.3651;

  D.3630.a = x;
  D.3630.b = 2;
  D.3631 = {};
  D.3651 = use_pp (&D.3630, &D.3631);
  goto <D.3653>;
  <D.3653>:
  D.3630 = {CLOBBER(eol)};
  D.3631 = {CLOBBER(eol)};
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function loop_lit (loop_lit, funcdef_no=4, decl_uid=3633, cgraph_uid=5, symbol_order=4)

long int loop_lit (int n)
{
  char D.3637[16];
  int i;
  long int t;
  long int D.3655;
  char D.3654;

  t = 0;
  i = 0;
  goto <D.3641>;
  <D.3640>:
  D.3637 = {};
  _1 = fmt_err (&D.3637, 16, i);
  D.3654 = *_1;
  _2 = (long int) D.3654;
  t = t + _2;
  D.3637 = {CLOBBER(eol)};
  i = i + 1;
  <D.3641>:
  if (i < n) goto <D.3640>; else goto <D.3638>;
  <D.3638>:
  D.3655 = t;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}


