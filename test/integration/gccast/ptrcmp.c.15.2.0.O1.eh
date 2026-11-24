
;; Function first (first, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int first ()
{
  char * * list;
  int D.4486;

  _1 = get_handle ();
  _2 = (long int) _1;
  list = (char * *) _2;
  if (list != 0B) goto <D.4484>; else goto <D.4485>;
  <D.4484>:
  _3 = *list;
  use (_3);
  _4 = list + 8;
  _5 = *_4;
  use (_5);
  D.4486 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4487>;
  <D.4485>:
  D.4486 = 0;
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function same (same, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

int same ()
{
  char * p;
  int D.4490;

  _1 = get_word ();
  p = (char *) _1;
  if (p == 0B) goto <D.4488>; else goto <D.4489>;
  <D.4488>:
  D.4490 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4491>;
  <D.4489>:
  use (p);
  D.4490 = 0;
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function narrow (narrow, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

int narrow ()
{
  char * p;
  int D.4494;

  _1 = get_handle ();
  _2 = (short int) _1;
  _3 = (long int) _2;
  p = (char *) _3;
  if (p != 0B) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  use (p);
  <D.4493>:
  D.4494 = 0;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function direct (direct, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

int direct ()
{
  char * q;
  int D.4498;

  _1 = get_handle ();
  _2 = (long int) _1;
  q = (char *) _2;
  if (q != 0B) goto <D.4496>; else goto <D.4497>;
  <D.4496>:
  use (q);
  <D.4497>:
  D.4498 = 0;
  goto <D.4499>;
  <D.4499>:
  return D.4498;
}


