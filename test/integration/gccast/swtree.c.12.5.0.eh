
;; Function name_of (name_of, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

const char * name_of (int t)
{
  const char * D.3659;

  switch (t) <default: <D.3623>, case 1: <D.3613>, case 2: <D.3614>, case 3: <D.3615>, case 4: <D.3616>, case 5: <D.3617>, case 6: <D.3618>, case 7: <D.3619>, case 8: <D.3620>, case 9: <D.3621>, case 10: <D.3622>>
  <D.3613>:
  D.3659 = "one";
  goto <D.3660>;
  <D.3614>:
  D.3659 = "two";
  goto <D.3660>;
  <D.3615>:
  D.3659 = "three";
  goto <D.3660>;
  <D.3616>:
  D.3659 = "four";
  goto <D.3660>;
  <D.3617>:
  D.3659 = "five";
  goto <D.3660>;
  <D.3618>:
  D.3659 = "six";
  goto <D.3660>;
  <D.3619>:
  D.3659 = "seven";
  goto <D.3660>;
  <D.3620>:
  D.3659 = "eight";
  goto <D.3660>;
  <D.3621>:
  D.3659 = "nine";
  goto <D.3660>;
  <D.3622>:
  D.3659 = "ten";
  goto <D.3660>;
  <D.3623>:
  D.3659 = "other";
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function f_names (f_names, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

void f_names (int n)
{
  int i;

  i = 0;
  goto <D.3632>;
  <D.3631>:
  _1 = next ();
  _2 = name_of (_1);
  use (_2);
  i = i + 1;
  <D.3632>:
  if (i < n) goto <D.3631>; else goto <D.3629>;
  <D.3629>:
  return;
}



;; Function f_sw5 (f_sw5, funcdef_no=2, decl_uid=3634, cgraph_uid=3, symbol_order=2)

int f_sw5 (int x)
{
  int D.3662;

  switch (x) <default: <D.3661>, case 1: <D.3636>, case 3: <D.3637>, case 5: <D.3638>, case 7: <D.3639>, case 9: <D.3640>>
  <D.3636>:
  usei (10);
  goto <D.3641>;
  <D.3637>:
  usei (30);
  goto <D.3641>;
  <D.3638>:
  usei (50);
  goto <D.3641>;
  <D.3639>:
  usei (70);
  goto <D.3641>;
  <D.3640>:
  usei (90);
  goto <D.3641>;
  <D.3641>:
  <D.3661>:
  D.3662 = x;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function f_sw4 (f_sw4, funcdef_no=3, decl_uid=3643, cgraph_uid=4, symbol_order=3)

int f_sw4 (int x)
{
  int D.3664;

  switch (x) <default: <D.3649>, case 2: <D.3645>, case 4: <D.3646>, case 6: <D.3647>, case 8: <D.3648>>
  <D.3645>:
  usei (2);
  goto <D.3650>;
  <D.3646>:
  usei (4);
  goto <D.3650>;
  <D.3647>:
  usei (6);
  goto <D.3650>;
  <D.3648>:
  usei (8);
  goto <D.3650>;
  <D.3649>:
  usei (0);
  goto <D.3650>;
  <D.3650>:
  D.3664 = x;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function f_sw3 (f_sw3, funcdef_no=4, decl_uid=3652, cgraph_uid=5, symbol_order=4)

int f_sw3 (int x)
{
  int D.3667;

  switch (x) <default: <D.3666>, case 3: <D.3654>, case 5: <D.3655>, case 9: <D.3656>>
  <D.3654>:
  usei (3);
  goto <D.3657>;
  <D.3655>:
  usei (5);
  goto <D.3657>;
  <D.3656>:
  usei (9);
  goto <D.3657>;
  <D.3657>:
  <D.3666>:
  D.3667 = x;
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}


