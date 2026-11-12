/* match.pd: (-A) * (-B) -> A * B, x * -1 -> -x, (X * CST) * Y ->
   (X * Y) * CST.  */
unsigned r1 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; unsigned v = -b; unsigned u = t * v; return u * c; }
unsigned r2 (unsigned a, unsigned b) { unsigned t = -a; unsigned u = t * 5; return u * b; }
unsigned r3 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; unsigned u = t * b; unsigned w = c * 7; return u * w; }
int r4 (int a, int b) { int t = a * -1; return t + b; }
unsigned r5 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; unsigned d = b - c; return t * d; }
int r6 (int a, int b) { int t = -a; return t * 3 + b; }
int r7 (int a, int b) { int c = -1; if (b) c = -1; return a * c + b; }
