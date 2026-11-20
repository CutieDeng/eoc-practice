
;; Function main (main, funcdef_no=1, decl_uid=4917, cgraph_uid=3, symbol_order=2)

int main (int argc, char * * argv)
{
  int i;
  int buf[4];
  struct FILE * f;
  const char * name;
  int D.4930;

  name = MEM[(char * *)argv + 8B];
  f = fopen (name, "wb");
  if (f == 0B) goto <D.4928>; else goto <D.4929>;
  <D.4928>:
  D.4930 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4932>;
  <D.4929>:
  i = 0;
  goto <D.4926>;
  <D.4925>:
  _1 = i & 3;
  buf[_1] = i;
  ctx.0_2 = ctx;
  enc (ctx.0_2, &buf, i, f);
  i = i + 1;
  <D.4926>:
  if (i <= 24) goto <D.4925>; else goto <D.4923>;
  <D.4923>:
  ctx.1_3 = ctx;
  enc (ctx.1_3, 0B, 0, f);
  fclose (f);
  D.4930 = 0;
  goto <D.4932>;
  <D.4932>:
  buf = {CLOBBER(eos)};
  goto <D.4931>;
  D.4930 = 0;
  goto <D.4931>;
  <D.4931>:
  return D.4930;
}


