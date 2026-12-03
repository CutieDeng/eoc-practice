
;; Function e1 (e1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

_Float16 e1 (_Float16 x)
{
  _Float16 D.3633;

  D.3633 = __builtin_sqrtf16 (x);
  goto <D.3634>;
  <D.3634>:
  return D.3633;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

_Float16 e2 (_Float16 x, int c)
{
  _Float16 r;
  _Float16 D.3637;

  r = __builtin_sqrtf16 (x);
  if (c != 0) goto <D.3635>; else goto <D.3636>;
  <D.3635>:
  r = r + x;
  <D.3636>:
  D.3637 = r;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

void e3 (_Float16 x)
{
  __builtin_sqrtf16 (x);
  return;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=3616, cgraph_uid=4, symbol_order=3)

_Float32 e4 (_Float32 x)
{
  _Float32 D.3639;

  D.3639 = __builtin_sqrtf32 (x);
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function e5 (e5, funcdef_no=4, decl_uid=3619, cgraph_uid=5, symbol_order=4)

_Float64 e5 (_Float64 x)
{
  _Float64 D.3641;

  D.3641 = __builtin_sqrtf64 (x);
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}



;; Function e6 (e6, funcdef_no=5, decl_uid=3622, cgraph_uid=6, symbol_order=5)

_Float32x e6 (_Float32x x)
{
  _Float32x D.3643;

  D.3643 = __builtin_sqrtf32x (x);
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function e7 (e7, funcdef_no=6, decl_uid=3625, cgraph_uid=7, symbol_order=6)

void e7 (_Float32 x)
{
  __builtin_sqrtf32 (x);
  return;
}



;; Function e8 (e8, funcdef_no=7, decl_uid=3629, cgraph_uid=8, symbol_order=7)

_Float16 e8 (_Float16 x, _Float16 * p)
{
  _Float16 r;
  _Float16 D.3645;

  r = __builtin_sqrtf16 (x);
  *p = x;
  D.3645 = r * r;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}


