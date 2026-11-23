
;; Function init_obj (init_obj, funcdef_no=1, decl_uid=4914, cgraph_uid=2, symbol_order=1)

int init_obj (void * * obj)
{
  int D.4942;

  _1 = mk ();
  *obj = _1;
  _2 = *obj;
  if (_2 == 0B) goto <D.4940>; else goto <D.4941>;
  <D.4940>:
  __stderrp.0_3 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.0_3);
  D.4942 = -12;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4943>;
  <D.4941>:
  D.4942 = 0;
  goto <D.4943>;
  <D.4943>:
  return D.4942;
}



;; Function first (first, funcdef_no=2, decl_uid=4917, cgraph_uid=3, symbol_order=2)

int first (int n)
{
  int e;
  void * o;
  int D.4946;

  e = init_obj (&o);
  if (e < 0) goto <D.4944>; else goto <D.4945>;
  <D.4944>:
  D.4946 = e;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4948>;
  <D.4945>:
  o.1_1 = o;
  _2 = use (o.1_1);
  D.4946 = n + _2;
  goto <D.4948>;
  <D.4948>:
  o = {CLOBBER(eos)};
  goto <D.4947>;
  <D.4947>:
  return D.4946;
}



;; Function second (second, funcdef_no=3, decl_uid=4922, cgraph_uid=4, symbol_order=3)

int second (int n)
{
  int e;
  void * o;
  int D.4951;

  e = init_obj (&o);
  if (e < 0) goto <D.4949>; else goto <D.4950>;
  <D.4949>:
  D.4951 = e;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4953>;
  <D.4950>:
  o.2_1 = o;
  _2 = use (o.2_1);
  D.4951 = _2 - n;
  goto <D.4953>;
  <D.4953>:
  o = {CLOBBER(eos)};
  goto <D.4952>;
  <D.4952>:
  return D.4951;
}



;; Function init_obj2 (init_obj2, funcdef_no=4, decl_uid=4927, cgraph_uid=5, symbol_order=4)

int init_obj2 (void * * obj)
{
  int D.4956;

  _1 = mk ();
  *obj = _1;
  _2 = *obj;
  if (_2 == 0B) goto <D.4954>; else goto <D.4955>;
  <D.4954>:
  __stderrp.3_3 = __stderrp;
  __builtin_fwrite ("Could not allocate\n", 1, 19, __stderrp.3_3);
  D.4956 = -12;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4957>;
  <D.4955>:
  D.4956 = 0;
  goto <D.4957>;
  <D.4957>:
  return D.4956;
}



;; Function through_param (through_param, funcdef_no=5, decl_uid=4931, cgraph_uid=6, symbol_order=5)

int through_param (void * * slot, int n)
{
  int e;
  int D.4958;

  e = init_obj2 (slot);
  D.4958 = e + n;
  goto <D.4959>;
  <D.4959>:
  return D.4958;
}



;; Function through_param2 (through_param2, funcdef_no=6, decl_uid=4936, cgraph_uid=7, symbol_order=6)

int through_param2 (void * * slot, int n)
{
  int e;
  int D.4960;

  e = init_obj2 (slot);
  D.4960 = e - n;
  goto <D.4961>;
  <D.4961>:
  return D.4960;
}


