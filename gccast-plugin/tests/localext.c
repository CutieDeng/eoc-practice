/* Block-scope function declarations in the GENERIC / GIMPLE bind
   (print_declaration of a FUNCTION_DECL): the return type, the name and
   dump_function_declaration's list -- the argument types, "void" for an
   empty prototype, ", ..." when variadic, nothing when unprototyped (an
   empty list is a prototype in C23, GCC 15's default, and unprototyped
   in GCC 12's gnu17).  */
int use_all (int x)
{
  extern int none ();
  extern int two (int, char *);
  extern long empty (void);
  extern int vary (const char *, ...);
  return none () + two (x, 0) + (int) empty () + vary ("%d", x);
}
