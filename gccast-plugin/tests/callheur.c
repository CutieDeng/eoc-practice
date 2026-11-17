/* Library builtins in two analyses.  profile_estimate's call heuristic
   skips only gimple_inexpensive_call_p callees (is_inexpensive_builtin),
   so a guarded putchar is predicted not taken; pure-const sets can_free
   for a BUILT_IN_NORMAL call that is not nonfreeing_call_p (putchar has
   no leaf attribute); a call to a function that is not a builtin does not
   set it.  putchar has no builtin_fnspec in 12.5 or 15.2.  */
extern int putchar (int);
extern int ext (int);

int g1 (int x) { if (x) putchar (x); return x; }
int g2 (int x) { int r = 0; if (x > 3) r = ext (x); return r; }
int g3 (int x, int y) { if (x < y) { putchar (y); putchar (x); } return x + y; }
