/* reassoc1: break_up_subtract and repropagate_negates.  */
unsigned s1 (unsigned x, unsigned y, unsigned z) { return (y - z) * x; }
unsigned s2 (unsigned a, unsigned b, unsigned c) { return a - b + c; }
unsigned s3 (unsigned a, unsigned c, unsigned d) { unsigned t = c + d; return a - t; }
unsigned s4 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; return t - b + c; }
unsigned s5 (unsigned *a, unsigned k, int n) { unsigned t = 0; for (int i = 0; i < n; i++) t = t - a[i] + k; return t; }
unsigned s6 (unsigned a, unsigned b, unsigned c) { unsigned t = a - b; return t - c; }
unsigned s7 (unsigned a, unsigned b, unsigned c, unsigned *p, int f) { unsigned r; if (f) { r = a - b + c; *p = r; } else { r = b - c + a; p[1] = r; } return r * 3; }
unsigned s8 (unsigned a, unsigned b) { return a - b + b; }
unsigned s9 (unsigned a, unsigned b) { unsigned t = -a; return t - b; }
unsigned s10 (unsigned x, unsigned y) { unsigned t = 5 - x; return t + y; }
