/* gimplify_init_constructor clearing: CLEAR_RATIO 4 (aarch64), GCC 15's
   clearing of a padded register-sized record; dse1 trims the clearing
   store (maybe_trim_constructor_store) */
extern void use (void *);
struct P { char c; int i; };
void c_pad (void) { struct P p = {1, 2}; use (&p); }
void c_zeros (void) { int v[10] = {1, 0, 0, 0, 0, 0, 0, 0, 0, 0}; use (v); }
