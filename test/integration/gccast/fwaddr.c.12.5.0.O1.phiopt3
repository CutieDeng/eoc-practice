
;; Function f_find (f_find, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

int f_find (int key, struct E * tab_out)
{
  int i;
  int j;
  struct E tab[4];
  int _1;
  int _2;
  int _5;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993457]:
  # j_21 = PHI <j_17(3), 0(2)>
  _1 = j_21 * 3;
  tab[j_21].k = _1;
  tab[j_21].a = 0B;
  j_17 = j_21 + 1;
  if (j_17 <= 3)
    goto <bb 3>; [80.00%]
  else
    goto <bb 4>; [20.00%]

  <bb 4> [local count: 214748368]:
  use (&tab);

  <bb 5> [local count: 704093001]:
  # i_22 = PHI <i_11(7), 0(4)>
  _2 = MEM <struct E[4]> [(struct E *)&tab][i_22].k;
  if (_2 == key_10(D))
    goto <bb 6>; [5.50%]
  else
    goto <bb 7>; [94.50%]

  <bb 6> [local count: 38725115]:
  *tab_out_12(D) = MEM <struct E[4]> [(struct E *)&tab][i_22];
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 665367886]:
  i_11 = i_22 + 1;
  if (i_11 <= 3)
    goto <bb 5>; [80.00%]
  else
    goto <bb 8>; [20.00%]

  <bb 8> [local count: 214748368]:
  # _5 = PHI <i_22(6), -1(7)>
  tab ={v} {CLOBBER(eol)};
  return _5;

}



;; Function f_store (f_store, funcdef_no=1, decl_uid=3629, cgraph_uid=2, symbol_order=1)

void f_store (int i, int x)
{
  int v[8];
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = i_2(D) & 7;
  MEM <int[8]> [(int *)&v][_1] = x_4(D);
  use (&v);
  v ={v} {CLOBBER(eol)};
  return;

}


