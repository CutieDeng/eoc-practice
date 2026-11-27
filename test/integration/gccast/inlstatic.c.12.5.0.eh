
;; Function setup (setup, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int setup (int n)
{
  static const int inner = 7;
  int k;
  static int unused_s;
  static const int chans = 2;
  static const int rate = 8000;
  int D.3624;

  k = n + 1;
  take (&rate, &chans, k);
  sink (&inner);
  D.3624 = k;
  goto <D.3625>;
  <D.3625>:
  return D.3624;
}



;; Function main (main, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1)

int main (int argc, char * * argv)
{
  int r;
  int D.3626;

  r = setup (argc);
  _1 = argv != 0B;
  _2 = (int) _1;
  D.3626 = r + _2;
  goto <D.3627>;
  D.3626 = 0;
  goto <D.3627>;
  <D.3627>:
  return D.3626;
}


