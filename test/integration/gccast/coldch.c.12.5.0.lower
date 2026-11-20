
;; Function cold_loop (cold_loop, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

__attribute__((cold))
int cold_loop (int n)
{
  int i;
  int s;
  int D.3654;
  int D.3653;

  s = 0;
  i = 0;
  goto <D.3616>;
  <D.3615>:
  D.3653 = get (i);
  s = D.3653 + s;
  i = i + 1;
  <D.3616>:
  if (i < n) goto <D.3615>; else goto <D.3613>;
  <D.3613>:
  D.3654 = s;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function cold_const (cold_const, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

__attribute__((cold))
int cold_const ()
{
  int i;
  int s;
  int D.3657;
  int D.3656;

  s = 0;
  i = 0;
  goto <D.3625>;
  <D.3624>:
  D.3656 = get (i);
  s = D.3656 + s;
  i = i + 1;
  <D.3625>:
  if (i <= 9) goto <D.3624>; else goto <D.3622>;
  <D.3622>:
  D.3657 = s;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function cold_guard (cold_guard, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

__attribute__((cold))
void cold_guard (int n)
{
  int i;

  if (n <= 0) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3661>;
  <D.3660>:
  i = 0;
  goto <D.3633>;
  <D.3632>:
  _1 = get (i);
  put (_1);
  i = i + 1;
  <D.3633>:
  if (i < n) goto <D.3632>; else goto <D.3630>;
  <D.3630>:
  <D.3661>:
  return;
}



;; Function cold_inv (cold_inv, funcdef_no=3, decl_uid=3636, cgraph_uid=4, symbol_order=3)

__attribute__((cold))
void cold_inv (int n, int m)
{
  int i;

  i = 0;
  goto <D.3642>;
  <D.3641>:
  put (i);
  i = i + 1;
  <D.3642>:
  if (i < n) goto <D.3662>; else goto <D.3639>;
  <D.3662>:
  if (m > 3) goto <D.3641>; else goto <D.3639>;
  <D.3639>:
  return;
}



;; Function hot_loop (hot_loop, funcdef_no=4, decl_uid=3644, cgraph_uid=5, symbol_order=4)

int hot_loop (int n)
{
  int i;
  int s;
  int D.3664;
  int D.3663;

  s = 0;
  i = 0;
  goto <D.3651>;
  <D.3650>:
  D.3663 = get (i);
  s = D.3663 + s;
  i = i + 1;
  <D.3651>:
  if (i < n) goto <D.3650>; else goto <D.3648>;
  <D.3648>:
  D.3664 = s;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}


