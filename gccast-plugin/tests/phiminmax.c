/* pass_phiopt beyond the constant arms: value_replacement (v*, p1),
   minmax_replacement (m*, x1, x2) and the match.pd COND_EXPR rules that
   GCC 15 applies through match_simplify_replacement, with the middle
   statement moved before the condition (negate a3, a4, the (a != b)
   group n*, zero_one z1, (a > 1) ? 0 : (cast) a c1).  GCC 12.5 does most
   of the value shapes in phiopt2 (value_replacement), GCC 15 in phiopt1
   (match.pd).  */

int v1 (int a, int b) { int r = b; if (a != b) r = a; return r; }
int v2 (int a) { int r = 0; if (a != 0) r = a; return r; }
int v3 (int x, int y) { int r = y; if (x != 0) r = x + y; return r; }
int v4 (int x, int y) { int r = 0; if (x != 0) r = x * y; return r; }
unsigned v5 (unsigned x, int y) { unsigned r = x; if (y != 0) r = x << y; return r; }
int v6 (int a) { int i = 6; if (a != 4) i = a; return i != 0; }
int v8 (unsigned n) { unsigned u = 4294967295u; if (n != 0) u = n - 1; return u; }

int m1 (int a, int b) { int r = b; if (a < b) r = a; return r; }
int m2 (int a, int b) { int r = b; if (a > b) r = a; return r; }
int m3 (int a) { int r = 10; if (a < 10) r = a; return r; }
int m4 (int a) { int r = 9; if (a < 10) r = a; return r; }
unsigned m5 (unsigned a) { unsigned r = 1; if (a != 0) r = a; return r; }
int m6 (int a) { int x = 100; if (a <= 100) x = a > 5 ? a : 5; return x; }
int m7 (int a, int b) { int r = a; if (a <= b) r = b; return r; }
unsigned m8 (unsigned a) { unsigned r = a; if (a == 0) r = 1; return r; }

int a3 (int a) { int r = -a; if (a != 0) r = a; return r; }
int a4 (int x) { int r = 0; if (x <= 0) r = -x; return r; }

int n1 (int a, int b) { int r = 0; if (a != b) r = a - b; return r; }
int n2 (int a, int b) { int r = a; if (a != b) r = a & b; return r; }

int x1 (int a, int b, int c)
{
  int r;
  if (a < b)
    r = a < c ? a : c;
  else
    r = b < c ? b : c;
  return r;
}
int x2 (int a) { int r = 10; if (a > 10) r = a < 20 ? a : 20; return r; }

unsigned p1 (unsigned x, int y) { unsigned r = x; if (y != 0) r = x << (y & 31); return r; }
int z1 (_Bool f, int x, int y) { int r = y; if (f) r = x + y; return r; }
unsigned c1 (unsigned a) { unsigned r = a; if (a > 1) r = 0; return r; }
