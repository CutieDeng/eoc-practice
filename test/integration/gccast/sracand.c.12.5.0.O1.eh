
;; Function first (first, funcdef_no=2, decl_uid=4060, cgraph_uid=3, symbol_order=2)

int first (int n)
{
  int e;
  void * o;
  int D.4085;

  e = init_obj (&o);
  if (e < 0) goto <D.4083>; else goto <D.4084>;
  <D.4083>:
  D.4085 = e;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4087>;
  <D.4084>:
  o.0_1 = o;
  _2 = use (o.0_1);
  D.4085 = n + _2;
  goto <D.4087>;
  <D.4087>:
  o = {CLOBBER(eol)};
  goto <D.4086>;
  <D.4086>:
  return D.4085;
}



;; Function init_obj (init_obj, funcdef_no=1, decl_uid=4057, cgraph_uid=2, symbol_order=1)

int init_obj (void * * obj)
{
  int D.4090;

  _1 = mk ();
  *obj = _1;
  _2 = *obj;
  if (_2 == 0B) goto <D.4088>; else goto <D.4089>;
  <D.4088>:
  __stderrp.1_3 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.1_3);
  D.4090 = -12;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4091>;
  <D.4089>:
  D.4090 = 0;
  goto <D.4091>;
  <D.4091>:
  return D.4090;
}



;; Function second (second, funcdef_no=3, decl_uid=4065, cgraph_uid=4, symbol_order=3)

int second (int n)
{
  int e;
  void * o;
  int D.4094;

  e = init_obj (&o);
  if (e < 0) goto <D.4092>; else goto <D.4093>;
  <D.4092>:
  D.4094 = e;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4096>;
  <D.4093>:
  o.2_1 = o;
  _2 = use (o.2_1);
  D.4094 = _2 - n;
  goto <D.4096>;
  <D.4096>:
  o = {CLOBBER(eol)};
  goto <D.4095>;
  <D.4095>:
  return D.4094;
}



;; Function through_param (through_param, funcdef_no=5, decl_uid=4074, cgraph_uid=6, symbol_order=5)

int through_param (void * * slot, int n)
{
  int e;
  int D.4097;

  e = init_obj2 (slot);
  D.4097 = e + n;
  goto <D.4098>;
  <D.4098>:
  return D.4097;
}



;; Function init_obj2 (init_obj2, funcdef_no=4, decl_uid=4070, cgraph_uid=5, symbol_order=4)

int init_obj2 (void * * obj)
{
  int D.4101;

  _1 = mk ();
  *obj = _1;
  _2 = *obj;
  if (_2 == 0B) goto <D.4099>; else goto <D.4100>;
  <D.4099>:
  __stderrp.3_3 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.3_3);
  D.4101 = -12;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4102>;
  <D.4100>:
  D.4101 = 0;
  goto <D.4102>;
  <D.4102>:
  return D.4101;
}



;; Function through_param2 (through_param2, funcdef_no=6, decl_uid=4079, cgraph_uid=7, symbol_order=6)

int through_param2 (void * * slot, int n)
{
  int e;
  int D.4103;

  e = init_obj2 (slot);
  D.4103 = e - n;
  goto <D.4104>;
  <D.4104>:
  return D.4103;
}


