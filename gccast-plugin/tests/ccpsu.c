/* CCP substitute_and_fold: fold_stmt (&i, follow_single_use_edges) after a
   substitution -- a definition looked through only for a single-use name
   (statements queued for removal still count), nested results built as
   statements.  */
unsigned ea (unsigned a, int f) { unsigned c = 5; if (f) c = 5; unsigned t = -a; return t * c; }
unsigned eb (unsigned a, int f) { unsigned c = 5; if (f) c = 5; unsigned t = -a; return t * c + t; }
unsigned ec (unsigned a, int f) { unsigned c = 5; if (f) c = 5; unsigned t = -a; return c + t; }
void ed (unsigned a, int f, unsigned *p) { unsigned z = 0; unsigned c = 5; if (f) { z = 0; c = 5; } unsigned t = -a; p[0] = t * z; p[1] = t * c; }
unsigned eb2 (unsigned a, int f, unsigned *p) { unsigned c = 5; if (f) c = 5; unsigned t = -a; p[0] = t; return t * c; }
