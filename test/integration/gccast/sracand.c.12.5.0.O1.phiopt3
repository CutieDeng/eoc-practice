
;; Function init_obj (init_obj, funcdef_no=1, decl_uid=4057, cgraph_uid=2, symbol_order=1)

int init_obj (void * * obj)
{
  void * _1;
  struct FILE * __stderrp.1_2;
  int _3;

  <bb 2> [local count: 1073741824]:
  _1 = mk ();
  *obj_7(D) = _1;
  if (_1 == 0B)
    goto <bb 3>; [0.22%]
  else
    goto <bb 4>; [99.78%]

  <bb 3> [local count: 2362232]:
  __stderrp.1_2 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.1_2);

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <-12(3), 0(2)>
  return _3;

}



;; Function init_obj2 (init_obj2, funcdef_no=4, decl_uid=4070, cgraph_uid=5, symbol_order=4)

int init_obj2 (void * * obj)
{
  void * _1;
  struct FILE * __stderrp.3_2;
  int _3;

  <bb 2> [local count: 1073741824]:
  _1 = mk ();
  *obj_7(D) = _1;
  if (_1 == 0B)
    goto <bb 3>; [0.22%]
  else
    goto <bb 4>; [99.78%]

  <bb 3> [local count: 2362232]:
  __stderrp.3_2 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.3_2);

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <-12(3), 0(2)>
  return _3;

}



;; Function first (first, funcdef_no=2, decl_uid=4060, cgraph_uid=3, symbol_order=2)

int first (int n)
{
  int e;
  void * o;
  void * o.0_1;
  int _2;
  int _3;
  int _10;

  <bb 2> [local count: 1073741824]:
  e_7 = init_obj (&o);
  if (e_7 < 0)
    goto <bb 4>; [42.09%]
  else
    goto <bb 3>; [57.91%]

  <bb 3> [local count: 621803889]:
  o.0_1 = o;
  _2 = use (o.0_1);
  _10 = _2 + n_9(D);

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <e_7(2), _10(3)>
  o ={v} {CLOBBER(eol)};
  return _3;

}



;; Function second (second, funcdef_no=3, decl_uid=4065, cgraph_uid=4, symbol_order=3)

int second (int n)
{
  int e;
  void * o;
  void * o.2_1;
  int _2;
  int _3;
  int _10;

  <bb 2> [local count: 1073741824]:
  e_7 = init_obj (&o);
  if (e_7 < 0)
    goto <bb 4>; [42.09%]
  else
    goto <bb 3>; [57.91%]

  <bb 3> [local count: 621803889]:
  o.2_1 = o;
  _2 = use (o.2_1);
  _10 = _2 - n_9(D);

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <e_7(2), _10(3)>
  o ={v} {CLOBBER(eol)};
  return _3;

}



;; Function through_param (through_param, funcdef_no=5, decl_uid=4074, cgraph_uid=6, symbol_order=5)

int through_param (void * * slot, int n)
{
  int e;
  int _6;

  <bb 2> [local count: 1073741824]:
  e_4 = init_obj2 (slot_2(D));
  _6 = e_4 + n_5(D);
  return _6;

}



;; Function through_param2 (through_param2, funcdef_no=6, decl_uid=4079, cgraph_uid=7, symbol_order=6)

int through_param2 (void * * slot, int n)
{
  int e;
  int _6;

  <bb 2> [local count: 1073741824]:
  e_4 = init_obj2 (slot_2(D));
  _6 = e_4 - n_5(D);
  return _6;

}


