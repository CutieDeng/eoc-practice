
;; Function f_thread (f_thread, funcdef_no=0, decl_uid=4478, cgraph_uid=1, symbol_order=0)

int f_thread ()
{
  int i;
  void * sd;
  int ret;
  int D.4525;

  ret = recv ();
  if (ret < 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  D.4525 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4535>;
  <D.4524>:
  goto <D.4484>;
  <D.4489>:
  ret = recv ();
  if (ret == -35) goto <D.4483>; else goto <D.4528>;
  <D.4528>:
  if (ret == -541478725) goto <D.4483>; else goto <D.4526>;
  goto <D.4527>;
  <D.4526>:
  if (ret < 0) goto <D.4529>; else goto <D.4530>;
  <D.4529>:
  D.4525 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4535>;
  <D.4530>:
  <D.4527>:
  if (ret >= 0) goto <D.4531>; else goto <D.4532>;
  <D.4531>:
  sd = side ();
  if (sd != 0B) goto <D.4533>; else goto <D.4534>;
  <D.4533>:
  i = 0;
  goto <D.4488>;
  <D.4487>:
  show (sd, i);
  i = i + 1;
  <D.4488>:
  _1 = count (sd);
  if (i < _1) goto <D.4487>; else goto <D.4485>;
  <D.4485>:
  <D.4534>:
  unref ();
  <D.4532>:
  <D.4484>:
  if (ret >= 0) goto <D.4489>; else goto <D.4483>;
  <D.4483>:
  D.4525 = 0;
  goto <D.4535>;
  <D.4535>:
  return D.4525;
}



;; Function f_ch (f_ch, funcdef_no=1, decl_uid=4495, cgraph_uid=2, symbol_order=1)

void f_ch (struct pic * p, int n)
{
  int x;
  int y;
  int x;
  int y;
  int i;

  i = 0;
  goto <D.4521>;
  <D.4520>:
  y = 0;
  goto <D.4511>;
  <D.4510>:
  x = 0;
  goto <D.4509>;
  <D.4508>:
  work (x, y);
  x = x + 1;
  <D.4509>:
  _1 = p->w;
  if (x < _1) goto <D.4508>; else goto <D.4506>;
  <D.4506>:
  y = y + 1;
  <D.4511>:
  _2 = p->h;
  if (y < _2) goto <D.4510>; else goto <D.4504>;
  <D.4504>:
  y = 0;
  goto <D.4519>;
  <D.4518>:
  x = 0;
  goto <D.4517>;
  <D.4516>:
  work (y, x);
  x = x + 1;
  <D.4517>:
  _3 = p->w;
  _4 = _3 / 2;
  if (x < _4) goto <D.4516>; else goto <D.4514>;
  <D.4514>:
  y = y + 1;
  <D.4519>:
  _5 = p->h;
  _6 = _5 / 2;
  if (y < _6) goto <D.4518>; else goto <D.4512>;
  <D.4512>:
  i = i + 1;
  <D.4521>:
  if (i < n) goto <D.4520>; else goto <D.4502>;
  <D.4502>:
  return;
}


