
;; Function c_full (c_full, funcdef_no=0, decl_uid=4498, cgraph_uid=1, symbol_order=0)

int c_full (struct L * dst)
{
  struct L D.4500;
  int D.4540;

  D.4500 = *lC0;
  D.4540 = copy (dst, &D.4500);
  goto <D.4543>;
  <D.4543>:
  D.4500 = {CLOBBER(eos)};
  goto <D.4542>;
  <D.4542>:
  return D.4540;
}



;; Function c_small (c_small, funcdef_no=1, decl_uid=4502, cgraph_uid=2, symbol_order=1)

int c_small (struct S * dst)
{
  struct S D.4504;
  int D.4544;

  D.4504.z0 = 0;
  D.4504.u.c = 120;
  D.4504.z1 = 0;
  D.4544 = copy (dst, &D.4504);
  goto <D.4546>;
  <D.4546>:
  D.4504 = {CLOBBER(eos)};
  goto <D.4545>;
  <D.4545>:
  return D.4544;
}



;; Function c_dimode (c_dimode, funcdef_no=2, decl_uid=4506, cgraph_uid=3, symbol_order=2)

int c_dimode (struct D * dst)
{
  struct D D.4508;
  int D.4547;

  D.4508.k = 0;
  D.4508.u.c = 121;
  D.4547 = copy (dst, &D.4508);
  goto <D.4549>;
  <D.4549>:
  D.4508 = {CLOBBER(eos)};
  goto <D.4548>;
  <D.4548>:
  return D.4547;
}



;; Function c_empty (c_empty, funcdef_no=3, decl_uid=4510, cgraph_uid=4, symbol_order=3)

int c_empty (struct E * dst)
{
  struct E D.4512;
  int D.4550;

  D.4512 = {};
  D.4512.a = 5;
  D.4550 = copy (dst, &D.4512);
  goto <D.4552>;
  <D.4552>:
  D.4512 = {CLOBBER(eos)};
  goto <D.4551>;
  <D.4551>:
  return D.4550;
}



;; Function c_local (c_local, funcdef_no=4, decl_uid=4514, cgraph_uid=5, symbol_order=4)

void c_local ()
{
  struct L l;

  l = *lC1;
  use (&l);
  l = {CLOBBER(eos)};
  return;
}



;; Function pick (pick, funcdef_no=5, decl_uid=4519, cgraph_uid=6, symbol_order=5)

int pick (const struct L * codec, struct L * dst)
{
  struct L D.4524;
  int nb;
  const struct L * best;
  const struct L * p;
  int D.4556;

  nb = 0;
  if (codec == 0B) goto <D.4554>; else goto <D.4555>;
  <D.4554>:
  D.4524 = *lC0;
  D.4556 = copy (dst, &D.4524);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4560>;
  <D.4560>:
  D.4524 = {CLOBBER(eos)};
  goto <D.4559>;
  <D.4555>:
  p = codec;
  goto <D.4526>;
  <D.4527>:
  _1 = p->nb;
  if (nb < _1) goto <D.4557>; else goto <D.4558>;
  <D.4557>:
  best = p;
  nb = p->nb;
  <D.4558>:
  p = p + 24;
  <D.4526>:
  _2 = p->nb;
  if (_2 != 0) goto <D.4527>; else goto <D.4525>;
  <D.4525>:
  D.4556 = copy (dst, best);
  goto <D.4559>;
  <D.4559>:
  return D.4556;
}



;; Function caller (caller, funcdef_no=6, decl_uid=4531, cgraph_uid=7, symbol_order=6)

int caller (const struct L * const * codecs, struct L * dst, int n)
{
  int i;
  int r;
  int D.4562;
  int D.4561;

  r = 0;
  i = 0;
  goto <D.4538>;
  <D.4537>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = codecs + _2;
  _4 = *_3;
  D.4561 = pick (_4, dst);
  r = D.4561 + r;
  i = i + 1;
  <D.4538>:
  if (i < n) goto <D.4537>; else goto <D.4535>;
  <D.4535>:
  D.4562 = r;
  goto <D.4563>;
  <D.4563>:
  return D.4562;
}


