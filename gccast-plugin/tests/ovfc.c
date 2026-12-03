void g1 (void); void h (int);
/* constants after propagation: overflows into unsigned char */
void c1 (void) { unsigned char a = 100, b = 200, r; int o = __builtin_add_overflow (a, b, &r); h (o); h (r); }
/* constants in the call */
void c2 (void) { int r; int o = __builtin_mul_overflow (1000000, 1000000, &r); h (o); h (r); }
/* x + 0 */
void c3 (int x) { int r; int o = __builtin_add_overflow (x, 0, &r); h (o); h (r); }
/* x - x */
void c4 (int x) { int r; int o = __builtin_sub_overflow (x, x, &r); h (o); h (r); }
/* x * 1 */
void c5 (int x) { int r; int o = __builtin_mul_overflow (x, 1, &r); h (o); h (r); }
/* x * 0 */
void c6 (int x) { int r; int o = __builtin_mul_overflow (x, 0, &r); h (o); h (r); }
/* a narrower result: (unsigned char) of x + 0 */
void c7 (int x) { unsigned char r; int o = __builtin_add_overflow (x, 0, &r); h (o); h (r); }
/* constants through a local */
static int k (int a) { int r; if (__builtin_add_overflow (a, 2147483647, &r)) return -1; return r; }
void c8 (void) { h (k (1)); h (k (0)); }
/* only the result is used, constant operands after propagation */
void c9 (void) { int a = 7, b = 6, r; __builtin_mul_overflow (a, b, &r); h (r); }
