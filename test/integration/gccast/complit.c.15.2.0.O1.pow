
;; Function err_text (err_text, funcdef_no=0, decl_uid=4472, cgraph_uid=1, symbol_order=0)

const char * err_text (int err)
{
  char D.4474[64];
  const char * _5;

  <bb 2> [local count: 1073741824]:
  D.4474 = {};
  _5 = fmt_err (&D.4474, 64, err_3(D));
  D.4474 ={v} {CLOBBER(eos)};
  return _5;

}



;; Function sum_pair (sum_pair, funcdef_no=1, decl_uid=4476, cgraph_uid=2, symbol_order=1)

int sum_pair (int x)
{
  struct pair p;
  int _1;
  int _7;

  <bb 2> [local count: 1073741824]:
  p.a = x_3(D);
  _1 = x_3(D) + 1;
  p.b = _1;
  _7 = use_pp (&p, 0B);
  p ={v} {CLOBBER(eos)};
  return _7;

}



;; Function scalar_lit (scalar_lit, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

int scalar_lit (int x)
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = x_1(D) + 3;
  return _2;

}



;; Function pair_call (pair_call, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

int pair_call (int x)
{
  struct pair D.4488;
  struct pair D.4487;
  int _7;

  <bb 2> [local count: 1073741824]:
  D.4487.a = x_2(D);
  D.4487.b = 2;
  D.4488 = {};
  _7 = use_pp (&D.4487, &D.4488);
  D.4487 ={v} {CLOBBER(eos)};
  D.4488 ={v} {CLOBBER(eos)};
  return _7;

}



;; Function loop_lit (loop_lit, funcdef_no=4, decl_uid=4490, cgraph_uid=5, symbol_order=4)

long int loop_lit (int n)
{
  char D.4494[16];
  int i;
  long int t;
  char * _1;
  long int _2;
  char _10;

  <bb 2> [local count: 118111600]:
  if (n_7(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # t_17 = PHI <t_11(3), 0(2)>
  # i_19 = PHI <i_13(3), 0(2)>
  D.4494 = {};
  _1 = fmt_err (&D.4494, 16, i_19);
  _10 = *_1;
  _2 = (long int) _10;
  t_11 = _2 + t_17;
  D.4494 ={v} {CLOBBER(eos)};
  i_13 = i_19 + 1;
  if (n_7(D) > i_13)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # t_18 = PHI <t_11(3), 0(2)>
  return t_18;

}


