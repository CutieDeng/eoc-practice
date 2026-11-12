static const int tab[4] = { 3, 5, 7, 9 };
static const int tz[4] = { 1 };
struct S { int a; short b; char c; };
static const struct S ss[2] = { { 1, 2, 3 }, { 4, 5, 6 } };
static const char str[] = "hello";
const int gtab[3] = { 11, 12, 13 };
static int mtab[2] = { 1, 2 };
static const int m2[2][2] = { { 1, 2 }, { 3, 4 } };
static const int sz;
const int pz;
static const int sza[3];
int a1 (int f, int i) { int c = 2; if (f) c = 2; return tab[c] + tab[i]; }
int a2 (int f) { int c = 3; if (f) c = 3; return tz[c]; }
int a3 (int f) { int c = 1; if (f) c = 1; return ss[c].b + ss[c].c; }
int a4 (int f) { int c = 4; if (f) c = 4; return str[c]; }
int a5 (int f) { int c = 1; if (f) c = 1; return gtab[c]; }
int a6 (int f) { int c = 1; if (f) c = 1; mtab[0] = f; return mtab[c]; }
int a7 (int f) { int c = 5; if (f) c = 5; return tab[c]; }
int a8 (int f) { int c = 1; if (f) c = 1; const int *p = tab; return p[c]; }
int a9 (int f) { int c = 1; if (f) c = 1; return m2[c][1]; }
int b1 (void) { return tab[2] + ss[1].c; }
int b2 (void) { return sz + pz; }
int b3 (int f) { int c = 1; if (f) c = 1; return sza[c]; }
int b4 (void) { return sza[2]; }
