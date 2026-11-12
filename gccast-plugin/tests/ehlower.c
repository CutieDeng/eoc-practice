int g (int *);
void h (int);
void stop (void) __attribute__ ((noreturn));
void rel (int *);
void die (int *) __attribute__ ((noreturn));
int e1 (int f) { int a = f; g (&a); return a; }
void e2 (int f) { int a = f; g (&a); }
int e3 (int f) { int a = f; if (g (&a)) return 1; return a; }
int e4 (int n) { int s = 0; for (int i = 0; i < n; i++) { int a = i; if (g (&a)) break; if (a) continue; s += a; } return s; }
int e5 (int f) { int a = f; g (&a); { int b = a; g (&b); if (b) return b; } return a; }
void e6 (int f) { if (f) { int a = f; g (&a); stop (); } h (f); }
int e7 (int n) { int s = 0; for (int i = 0; i < n; i++) { int a = i; if (g (&a)) break; if (a > 5) break; s += a; } return s; }
