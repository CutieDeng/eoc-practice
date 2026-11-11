
;; Function t1 (t1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int t1 (int * p)
{
  int x;
  int D.3657;

  x = *p;
  if (p != 0B) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  D.3657 = x + 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3658>;
  <D.3656>:
  D.3657 = 0;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function t2 (t2, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=1)

int t2 (int a, int b, int * q)
{
  int x;
  int D.3664;

  if (a != 0) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  x = 1;
  *q = b;
  goto <D.3661>;
  <D.3660>:
  x = 0;
  <D.3661>:
  if (x != 0) goto <D.3662>; else goto <D.3663>;
  <D.3662>:
  D.3664 = b * 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3665>;
  <D.3663>:
  D.3664 = b + 7;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function t3 (t3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int t3 (int a, int b, int * q)
{
  int k;
  int D.3669;

  if (a > 10) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  k = 1;
  *q = a;
  goto <D.3668>;
  <D.3667>:
  k = 2;
  <D.3668>:
  switch (k) <default: <D.3622>, case 1: <D.3620>, case 2: <D.3621>>
  <D.3620>:
  D.3669 = b * 5;
  goto <D.3670>;
  <D.3621>:
  D.3669 = b + -9;
  goto <D.3670>;
  <D.3622>:
  D.3669 = 0;
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function t4 (t4, funcdef_no=3, decl_uid=3627, cgraph_uid=4, symbol_order=3)

int t4 (int n, int * q, int * r)
{
  int v;
  int i;
  int s;
  int D.3676;

  s = 0;
  i = 0;
  goto <D.3635>;
  <D.3634>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = q + _2;
  v = *_3;
  if (v > 0) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  s = s + v;
  goto <D.3673>;
  <D.3672>:
  s = s + -1;
  <D.3673>:
  if (v > 0) goto <D.3674>; else goto <D.3675>;
  <D.3674>:
  _4 = (long unsigned int) i;
  _5 = _4 * 4;
  _6 = r + _5;
  *_6 = s;
  <D.3675>:
  i = i + 1;
  <D.3635>:
  if (i < n) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  D.3676 = s;
  goto <D.3677>;
  <D.3677>:
  return D.3676;
}



;; Function t5 (t5, funcdef_no=4, decl_uid=3639, cgraph_uid=5, symbol_order=4)

int t5 (int * p, int c, int d)
{
  int v;
  int D.3682;

  v = d;
  if (c != 0) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  v = *p;
  <D.3679>:
  if (p != 0B) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  D.3682 = v * 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3683>;
  <D.3681>:
  D.3682 = v + 3;
  goto <D.3683>;
  <D.3683>:
  return D.3682;
}



;; Function t6 (t6, funcdef_no=5, decl_uid=3645, cgraph_uid=6, symbol_order=5)

unsigned int t6 (unsigned int a, unsigned int b, unsigned int * q)
{
  unsigned int x;
  unsigned int D.3688;

  x = a & 1;
  if (x != 0) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  *q = b;
  <D.3685>:
  if (x == 0) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  D.3688 = b;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3689>;
  <D.3687>:
  D.3688 = a;
  goto <D.3689>;
  <D.3689>:
  return D.3688;
}



;; Function t7 (t7, funcdef_no=6, decl_uid=3651, cgraph_uid=7, symbol_order=6)

int t7 (int * p, int c, int d)
{
  int x;
  int D.3694;

  x = d;
  if (c != 0) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  x = *p;
  <D.3691>:
  if (p != 0B) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  D.3694 = x;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3695>;
  <D.3693>:
  D.3694 = d + 1;
  goto <D.3695>;
  <D.3695>:
  return D.3694;
}


