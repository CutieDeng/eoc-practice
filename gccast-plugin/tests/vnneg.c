/* VN visit_nary_op: ([-]a) {*,/} ([-])b is -v for an available
   v = a {*,/} b; a missing -v is inserted at elimination
   (eliminate_insert).  n8: forwprop2 folds the inserted -a back into
   x * -3 (match.pd -(A * B) -> A * -B once DSE leaves a single use),
   which GCC 12's fre3 matches again because it keeps dead defs
   available; n9: slsr after the insertion.  */
unsigned n1 (unsigned x, unsigned *p, unsigned *q) { unsigned a = x * 3; unsigned b = x * -3u; *p = a; *q = b; return a + b; }
int n2 (int x, int y, int *p) { int a = x * y; int n = -x; int b = n * y; *p = a; return b; }
int n3 (int x, int y, int *p) { int n = -y; int a = x * n; int b = x * y; *p = a; return b; }
int n4 (int x, int y, int *p) { int a = x / y; int n = -x; int b = n / y; *p = a; return b; }
unsigned n5 (unsigned x, unsigned y, unsigned *p) { unsigned a = x / y; unsigned n = -x; unsigned b = n / y; *p = a; return b; }
int n6 (int x, int *p, int *q) { int a = x * 3; int c = -a; int b = x * -3; *p = a; *q = c; return b; }
int n7 (int x, int *p) { int a = x * 5; int b = x * -5; *p = a; return b; }
int n8 (int s, int c, int x, int *p, int *q) { int a = x * 3; int b = x * -3; *p = a; *q = b; int a1 = c * s; int a2 = (c + 1) * s; *p = a1; return a2; }
unsigned n9 (unsigned s, unsigned c, unsigned x, unsigned *p, unsigned *q) { unsigned a = x * 3; unsigned b = x * -3u; *p = a; *q = b; unsigned a1 = c * s; unsigned a2 = (c + 3) * s; unsigned a3 = (c + 6) * s; return a1 ^ a2 ^ a3; }
