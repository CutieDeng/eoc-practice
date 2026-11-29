/* match.pd rules on GCC API names of one batch: successive divisions
   (optimize_successive_divisions_p), exact divisions of pointer
   differences, min / max from a comparison, ctz of a product */
unsigned h1 (unsigned x) { unsigned y = x / 3; return y / 5; }
unsigned h2 (unsigned x) { unsigned y = x / 3; unsigned z = y % 5; return y / 5 + z; }
long h3 (int *p, int *q) { return (q - p) * 4; }
int h4 (int a) { return a <= 4 ? a : 5; }
int h5 (int a) { return a < 7 ? a : 6; }
unsigned h6 (unsigned x) { unsigned y = x * 8; return y / 4; }
int h7 (int a) { return a != 0 ? a : 1; }
long h8 (long *p, long *q) { long d = q - p; return d * 3; }
