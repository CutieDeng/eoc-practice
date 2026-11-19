/* gimplify_init_constructor: constant initializers dropped to the
   constant pool (*lCN), clearing first, element-wise stores */
extern void use (void *);
struct E { int k; const char *a, *b; };

void c_tab (void)
{
  struct E e[3] = { {1, "x", "y"}, {2, "x", "z"}, {0, "w", "y"} };
  use (e);
}
void c_tab2 (void)
{
  struct E e[3] = { {1, "x", "y"}, {2, "x", "z"}, {0, "w", "y"} };
  use (e);
}
void c_int8 (void) { int v[8] = {1, 2, 3, 4, 5, 6, 7, 8}; use (v); }
void c_int8b (void) { int v[8] = {1, 2, 3, 4, 5, 6, 7, 8}; use (v); }
void c_int4 (void) { int v[4] = {1, 2, 3, 4}; use (v); }
void c_int3 (void) { int v[3] = {1, 2, 3}; use (v); }
void c_int5 (void) { int v[5] = {1, 2, 3, 4, 5}; use (v); }
void c_ptrs (void) { const char *s[3] = {"a", "b", "a"}; use (s); }
void c_rec (void) { struct E e = {1, "q", "r"}; use (&e); }
void c_one (void) { struct E e = {0, "q", 0}; use (&e); }
void c_mid (void) { int v[10] = {0, 0, 0, 0, 1, 0, 0, 0, 0, 0}; use (v); }
void c_zeros6 (void) { int v[6] = {1, 0, 0, 0, 0, 0}; use (v); }
void c_var (int x) { int v[6] = {1, 2, 3, 4, 5, x}; use (v); }
void c_local (void)
{
  struct L { int a, b, c; } l[2] = { {1, 2, 3}, {4, 5, 6} };
  use (l);
}
