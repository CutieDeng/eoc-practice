/* reassoc1: GCC 12's swap_ops_for_binary_stmt moves the loop accumulator
   (a PHI using the statement's result) to the front.  */
unsigned long r1 (int *p, int n) { unsigned long t = 0; int x = *p; for (int i = 0; i < n; i++) t += (unsigned long) p + i; return t + x; }
unsigned r2 (unsigned *a, unsigned k, int n) { unsigned t = 0; for (int i = 0; i < n; i++) t = (a[i] + k) + t; return t; }
unsigned r3 (unsigned *a, unsigned *b, int n) { unsigned t = 1; for (int i = 0; i < n; i++) t = t + a[i] + b[i]; return t; }
