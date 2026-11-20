
;; Function main (main, funcdef_no=1, decl_uid=4060, cgraph_uid=2, symbol_order=2)

int main (int argc, char * * argv)
{
  int i;
  int buf[4];
  struct FILE * f;
  const char * name;
  int D.4073;

  name = MEM[(char * *)argv + 8B];
  f = fopen (name, "wb");
  if (f == 0B) goto <D.4071>; else goto <D.4072>;
  <D.4071>:
  D.4073 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4075>;
  <D.4072>:
  i = 0;
  goto <D.4069>;
  <D.4068>:
  _1 = i & 3;
  buf[_1] = i;
  ctx.0_2 = ctx;
  enc (ctx.0_2, &buf, i, f);
  i = i + 1;
  <D.4069>:
  if (i <= 24) goto <D.4068>; else goto <D.4066>;
  <D.4066>:
  ctx.1_3 = ctx;
  enc (ctx.1_3, 0B, 0, f);
  fclose (f);
  D.4073 = 0;
  goto <D.4075>;
  <D.4075>:
  buf = {CLOBBER(eol)};
  goto <D.4074>;
  D.4073 = 0;
  goto <D.4074>;
  <D.4074>:
  return D.4073;
}


