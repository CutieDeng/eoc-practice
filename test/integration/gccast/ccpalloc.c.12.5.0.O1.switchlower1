
;; Function box (box, funcdef_no=3, decl_uid=4824, cgraph_uid=4, symbol_order=3)

struct S * box (const void * u)
{
  struct S * item;

  <bb 2> [local count: 1073741824]:
  item_4 = malloc (16);
  if (item_4 != 0B)
    goto <bb 3>; [99.96%]
  else
    goto <bb 4>; [0.04%]

  <bb 3> [local count: 1073312329]:
  item_4->next = 0B;
  item_4->userdata = u_6(D);

  <bb 4> [local count: 1073741824]:
  return item_4;

}



;; Function cbox (cbox, funcdef_no=4, decl_uid=4828, cgraph_uid=5, symbol_order=4)

int * cbox (int n)
{
  int * p;
  long unsigned int _1;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) n_3(D);
  p_6 = calloc (_1, 4);
  if (p_6 != 0B)
    goto <bb 3>; [99.96%]
  else
    goto <bb 4>; [0.04%]

  <bb 3> [local count: 1073312329]:
  *p_6 = n_3(D);

  <bb 4> [local count: 1073741824]:
  return p_6;

}



;; Function sdup (sdup, funcdef_no=5, decl_uid=4832, cgraph_uid=6, symbol_order=5)

char * sdup (const char * s)
{
  char * d;

  <bb 2> [local count: 1073741824]:
  d_5 = strdup (s_3(D));
  if (d_5 != 0B)
    goto <bb 3>; [99.96%]
  else
    goto <bb 4>; [0.04%]

  <bb 3> [local count: 1073312329]:
  *d_5 = 120;

  <bb 4> [local count: 1073741824]:
  return d_5;

}



;; Function aal (aal, funcdef_no=6, decl_uid=4836, cgraph_uid=7, symbol_order=6)

void * aal ()
{
  void * p;

  <bb 2> [local count: 1073741824]:
  p_4 = aligned_alloc (64, 128);
  if (p_4 != 0B)
    goto <bb 3>; [99.96%]
  else
    goto <bb 4>; [0.04%]

  <bb 3> [local count: 1073312329]:
  MEM[(char *)p_4] = 0;

  <bb 4> [local count: 1073741824]:
  return p_4;

}


