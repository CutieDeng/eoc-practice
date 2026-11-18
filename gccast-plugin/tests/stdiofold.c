/* Builtin folding in lower_stmt (gimple_fold_builtin on every builtin
   call after gimplification): fprintf with a constant format becomes
   fputs, then fwrite or fputc by the string length; "%s" and "%c" become
   fputs and fputc; printf becomes puts or putchar; an empty format
   removes the call.  The calls that stay are in stdiokeep.c.  */
#include <stdio.h>

void f_plain (FILE *f) { fprintf (f, "hello\n"); }
void f_one (FILE *f) { fprintf (f, "x"); }
void f_empty (FILE *f, int n) { fprintf (f, ""); if (n) fprintf (f, "n"); }
void f_s (FILE *f, const char *s) { fprintf (f, "%s", s); }
void f_s_cst (FILE *f) { fprintf (f, "%s", "abc"); }
void f_c (FILE *f, int c) { fprintf (f, "%c", c); }
void f_fputs (FILE *f) { fputs ("ab", f); fputs ("", f); fputs ("z", f); }
void f_err (void) { fprintf (stderr, "err\n"); }
void p_plain (void) { printf ("hello\n"); }
void p_one (void) { printf ("x"); }
void p_nl (void) { printf ("\n"); }
void p_s_nl (const char *s) { printf ("%s\n", s); }
void p_c (int c) { printf ("%c", c); }
int p_loop (int n)
{
  int i;
  for (i = 0; i < n; i++)
    printf ("row\n");
  return i;
}
