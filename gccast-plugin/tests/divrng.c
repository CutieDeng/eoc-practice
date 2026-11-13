/* Division by a constant: match.pd's X / C1 cmp C2 range test
   (fold_div_compare) and the ranges of operator_div.  */
void g (int);
int r1 (int a) { int t = a / 16; g (t); if (t > 200000000) return 1; return 0; }
unsigned r2 (unsigned u, unsigned *p) { unsigned t = u / 3; p[0] = t; if (t > 1500000000u) return 1; return 0; }
int r3 (int n, int a, int *q)
{
  int s = 0;
  for (int i = 0; i < n; ++i)
    {
      int d = a / 8;
      q[i] = d;
      s = s + (d > 300000000);
    }
  return s;
}
int r4 (unsigned char c, int *p) { int t = c / 5; p[0] = t; return t < 60; }
int r5 (int a) { int t = a / 10; return t == 3; }
int r6 (int a) { int t = a / -4; return t > 5; }
int r7 (int a) { int t = a / 4; return t != 0; }
int r8 (int a, int b, int *p) { int t = a / 8; int u = t + b; p[0] = u; return t + 1; }
