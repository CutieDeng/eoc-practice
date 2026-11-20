
;; Function c_full (c_full, funcdef_no=0, decl_uid=3641, cgraph_uid=1, symbol_order=0)

int c_full (struct L * dst)
{
  struct L D.3643;
  int D.3683;

  D.3643 = *lC0;
  D.3683 = copy (dst, &D.3643);
  goto <D.3686>;
  <D.3686>:
  D.3643 = {CLOBBER(eol)};
  goto <D.3685>;
  <D.3685>:
  return D.3683;
}



;; Function c_small (c_small, funcdef_no=1, decl_uid=3645, cgraph_uid=2, symbol_order=1)

int c_small (struct S * dst)
{
  struct S D.3647;
  int D.3687;

  D.3647 = {};
  D.3647.u.c = 120;
  D.3687 = copy (dst, &D.3647);
  goto <D.3689>;
  <D.3689>:
  D.3647 = {CLOBBER(eol)};
  goto <D.3688>;
  <D.3688>:
  return D.3687;
}



;; Function c_dimode (c_dimode, funcdef_no=2, decl_uid=3649, cgraph_uid=3, symbol_order=2)

int c_dimode (struct D * dst)
{
  struct D D.3651;
  int D.3690;

  D.3651 = {};
  D.3651.u.c = 121;
  D.3690 = copy (dst, &D.3651);
  goto <D.3692>;
  <D.3692>:
  D.3651 = {CLOBBER(eol)};
  goto <D.3691>;
  <D.3691>:
  return D.3690;
}



;; Function c_empty (c_empty, funcdef_no=3, decl_uid=3653, cgraph_uid=4, symbol_order=3)

int c_empty (struct E * dst)
{
  struct E D.3655;
  int D.3693;

  D.3655 = {};
  D.3655.a = 5;
  D.3693 = copy (dst, &D.3655);
  goto <D.3695>;
  <D.3695>:
  D.3655 = {CLOBBER(eol)};
  goto <D.3694>;
  <D.3694>:
  return D.3693;
}



;; Function c_local (c_local, funcdef_no=4, decl_uid=3657, cgraph_uid=5, symbol_order=4)

void c_local ()
{
  struct L l;

  l = *lC1;
  use (&l);
  l = {CLOBBER(eol)};
  return;
}



;; Function caller (caller, funcdef_no=6, decl_uid=3674, cgraph_uid=7, symbol_order=6)

int caller (const struct L * const * codecs, struct L * dst, int n)
{
  int i;
  int r;
  int D.3698;
  int D.3697;

  r = 0;
  i = 0;
  goto <D.3681>;
  <D.3680>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = codecs + _2;
  _4 = *_3;
  D.3697 = pick (_4, dst);
  r = D.3697 + r;
  i = i + 1;
  <D.3681>:
  if (i < n) goto <D.3680>; else goto <D.3678>;
  <D.3678>:
  D.3698 = r;
  goto <D.3699>;
  <D.3699>:
  return D.3698;
}



;; Function pick (pick, funcdef_no=5, decl_uid=3662, cgraph_uid=6, symbol_order=5)

int pick (const struct L * codec, struct L * dst)
{
  struct L D.3667;
  int nb;
  const struct L * best;
  const struct L * p;
  int D.3702;

  nb = 0;
  if (codec == 0B) goto <D.3700>; else goto <D.3701>;
  <D.3700>:
  D.3667 = *lC0;
  D.3702 = copy (dst, &D.3667);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3706>;
  <D.3706>:
  D.3667 = {CLOBBER(eol)};
  goto <D.3705>;
  <D.3701>:
  p = codec;
  goto <D.3669>;
  <D.3670>:
  _1 = p->nb;
  if (nb < _1) goto <D.3703>; else goto <D.3704>;
  <D.3703>:
  best = p;
  nb = p->nb;
  <D.3704>:
  p = p + 24;
  <D.3669>:
  _2 = p->nb;
  if (_2 != 0) goto <D.3670>; else goto <D.3668>;
  <D.3668>:
  D.3702 = copy (dst, best);
  goto <D.3705>;
  <D.3705>:
  return D.3702;
}


