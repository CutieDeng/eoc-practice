
;; Function walk (walk, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int walk ()
{
  int i;
  char * * list;
  long unsigned int _1;
  long unsigned int _2;
  char * * _3;
  char * _4;
  int _6;
  char * * _18;
  char * _19;
  char * _20;

  <bb 2> [local count: 144196801]:
  list_11 = get_list ();
  if (list_11 == 0B)
    goto <bb 5>; [18.09%]
  else
    goto <bb 3>; [81.91%]

  <bb 3> [local count: 118111600]:
  _18 = list_11;
  _19 = *_18;
  if (_19 != 0B)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 955630225]:
  # _20 = PHI <_4(4), _19(3)>
  # i_21 = PHI <i_13(4), 0(3)>
  use (_20);
  i_13 = i_21 + 1;
  _1 = (long unsigned int) i_13;
  _2 = _1 * 8;
  _3 = list_11 + _2;
  _4 = *_3;
  if (_4 != 0B)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 144196801]:
  # _6 = PHI <0(2), i_13(4), 0(3)>
  return _6;

}


