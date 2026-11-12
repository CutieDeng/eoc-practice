/* copyprop's fold_stmt follows single-use SSA edges only
   (follow_single_use_edges): after DOM threading a single-argument PHI
   x = PHI <5> is propagated into t * x.  */
unsigned h (unsigned);
unsigned w1 (unsigned a, int f, unsigned b) { unsigned x; unsigned t = -a; if (f > 0) x = 5; else x = h (b); unsigned w = t * x; if (b > 10) { if (x == 5) return h (w); return w + 3; } return w; }
unsigned w2 (unsigned a, int f, unsigned b) { unsigned x; if (f > 0) x = 5; else x = h (b); unsigned t = -a; unsigned w = t * x; if (b > 10) { if (x == 5) return h (w); return w + 3; } return w; }
