
;; Function main (main, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

int main (int argc, char * * argv)
{
  int r;
  int D.4481;

  r = setup (argc);
  _1 = argv != 0B;
  _2 = (int) _1;
  D.4481 = r + _2;
  goto <D.4482>;
  D.4481 = 0;
  goto <D.4482>;
  <D.4482>:
  return D.4481;
}



;; Function setup (setup, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int setup (int n)
{
  static const int inner = 7;
  int k;
  static int unused_s;
  static const int chans = 2;
  static const int rate = 8000;
  int D.4483;

  k = n + 1;
  take (&rate, &chans, k);
  sink (&inner);
  D.4483 = k;
  goto <D.4484>;
  <D.4484>:
  return D.4483;
}


