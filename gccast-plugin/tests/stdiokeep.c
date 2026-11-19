/* printf-family calls that lower_stmt's builtin folding keeps: the value
   is used, the format has other directives or %%, "%s" with a constant
   argument but no newline (printf has no stdout to pass to fputs), no
   newline at the end.  strlen1's printf check (gimple-ssa-sprintf.cc)
   measures each of them.  */
#include <stdio.h>

int f_used (FILE *f) { return fprintf (f, "abc"); }
void f_args (FILE *f, int x) { fprintf (f, "%d\n", x); }
void f_pct (FILE *f) { fprintf (f, "100%%\n"); }
void f_err (void) { fprintf (stderr, "err: %s\n", "x"); }
void f_s_two (FILE *f, const char *s) { fprintf (f, "%s", s, 1); }
void p_s (void) { printf ("%s", "abc"); }
void p_nonl (void) { printf ("hello"); }
int p_used (void) { return printf ("hello\n"); }
/* a known argument range (t > 0): likely = max; a char array: [0, 15] */
void f_rng (FILE *f, long t) { if (t > 0) fprintf (f, "%ld\n", t); }
extern void fill (char *);
void f_arr (FILE *f) { char b[16]; fill (b); fprintf (f, "%s\n", b); }
