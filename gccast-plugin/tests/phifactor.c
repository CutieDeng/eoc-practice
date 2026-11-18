/* pass_phiopt's factor_out_conditional_conversion (12.5, casts, the
   selected PHI, half-diamonds) / factor_out_conditional_operation (15,
   one-operand operations on every PHI, diamonds too): the operation moves
   after the PHI of its operands.  */

int f1 (unsigned a) { int r = (int) a; if (a > 1) r = 0; return r; }
long f2 (int c, int a, int b) { long r; if (c) r = (long) a; else r = (long) b; return r; }
long f3 (int c, int a, long b) { long r = b; if (c) r = (long) a; return r; }
long f4 (int a) { long r = 5; if (a < 5) r = a; return r; }
int f5 (int c, int a, int b) { int r; if (c) r = -a; else r = -b; return r; }
int f6 (int c, int a, int b) { int r = -b; if (c) r = -a; return r; }
int f7 (_Bool c, _Bool x) { int r = 0; if (c) r = x; return r; }
unsigned f8 (unsigned char a, int c) { unsigned r = 300; if (c) r = a; return r; }
/* PR71016: the cast is not moved when its operand is not in the condition
   and another statement (not a MIN / MAX feeding it) precedes it.  */
long f9 (int c, int a, int b) { long r = 0; if (c) { int t = a * b; r = t; } return r; }
