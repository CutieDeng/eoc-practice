/* reassoc: a negate operand of a multiplication enters as its operand and
   -1 (try_special_add_to_ops); a trailing -1 negates the result
   (negate_result).  */
unsigned m1 (unsigned a, unsigned b) { unsigned t = -a; return t * b; }
unsigned m2 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; unsigned u = t * b; return u * c; }
unsigned m3 (unsigned a, unsigned b, unsigned c) { unsigned t = -a; unsigned u = t * c; unsigned v = -b; return u * v; }
unsigned m5 (unsigned a, unsigned b, unsigned c, unsigned d) { unsigned t = -c; unsigned u = a * b; u = u * t; return u * d; }
unsigned m6 (unsigned *p, unsigned b, int n) { unsigned s = 1; for (int i = 0; i < n; i++) { unsigned t = -p[i]; s = s * t * b; } return s; }
