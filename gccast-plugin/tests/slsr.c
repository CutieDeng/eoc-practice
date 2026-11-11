/* straight-line strength reduction (gimple-ssa-strength-reduction.cc);
   each product goes to an external call so that the early passes keep
   the multiplications apart */

void use (int);
void usel (long);
void usu (unsigned);

/* an SSA-name stride, increments 1 */
void t1 (int s, int c) { use (c * s); use ((c + 1) * s); use ((c + 2) * s); }

/* a constant stride */
void t2 (int c) { use (c * 7); use ((c + 2) * 7); use ((c + 5) * 7); }

/* an SSA-name stride with an initializer s * 3 */
void t3 (unsigned s, unsigned c) { usu (c * s); usu ((c + 3) * s); usu ((c + 6) * s); }

/* a negation */
void t4 (int c) { use (-c * 5); use ((c + 1) * 5); }

/* casts between the candidates */
void t5 (int c, long s) { usel ((long) c * s); usel ((long) (c + 1) * s); }

/* a loop */
void t6 (int s, int c, int n) { for (int i = 0; i < n; i++) use ((c + i) * s); }

/* references through a pointer: the index is converted to long unsigned
   int and to sizetype, which FRE identifies (types_compatible_p) */
void t7 (long *p, long i) { usel (p[i]); usel (p[i + 1]); usel (p[i + 2]); }

/* a chain of array references (CAND_REF) */
struct S { int a[16]; int b; };
int sq1 (struct S *p, int i) { return p->a[i] + p->a[i + 1] + p->a[i + 2]; }

/* a basis hidden by a phi */
int sq2 (int s, int c, int d) { int t = c * s; int u; if (d) u = c + 1; else u = c + 2; return t + u * s; }
