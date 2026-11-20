
;; Function main (main, funcdef_no=1, decl_uid=4917, cgraph_uid=3, symbol_order=2) (executed once)

int main (int argc, char * * argv)
{
  int i;
  int buf[4];
  struct FILE * f;
  const char * name;
  int _1;
  void * ctx.0_2;
  void * ctx.1_3;
  int _5;

  <bb 2> [local count: 50468885]:
  name_10 = MEM[(char * *)argv_9(D) + 8B];
  f_12 = fopen (name_10, "wb");
  if (f_12 == 0B)
    goto <bb 6>; [18.09%]
  else
    goto <bb 3>; [81.91%]

  <bb 3> [local count: 41339064]:

  <bb 4> [local count: 1032402761]:
  # i_21 = PHI <i_17(4), 0(3)>
  _1 = i_21 & 3;
  buf[_1] = i_21;
  ctx.0_2 = ctx;
  enc (ctx.0_2, &buf, i_21, f_12);
  i_17 = i_21 + 1;
  if (i_17 <= 24)
    goto <bb 4>; [96.00%]
  else
    goto <bb 5>; [4.00%]

  <bb 5> [local count: 41339064]:
  ctx.1_3 = ctx;
  enc (ctx.1_3, 0B, 0, f_12);
  fclose (f_12);

  <bb 6> [local count: 50468885]:
  # _5 = PHI <1(2), 0(5)>
  buf ={v} {CLOBBER(eos)};
  return _5;

}


