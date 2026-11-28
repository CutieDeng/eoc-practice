/* GCC >= 13: strlen's range-op handler makes its argument a GORI
   dependency of the result, so a pointer tested through strlen is tracked
   in the on-entry cache and dom2 exports the pointer + offset as nonnull
   (the dereference infers it); ifcombine's dump line shows the condition
   as the gimplifier rewrote it in place (BIT_AND_EXPR of values) */
extern unsigned long strlen (const char *);
extern void use (int);
void
f (char **argv, int j)
{
  char *s = argv[j];
  unsigned long n = strlen (s);
  unsigned long i;
  char c = s[0], d = s[1];
  if (((c == '-') | (d == '/')) && n > 1)
    {
      for (i = 0; i < n; i++)
        if (s[i] == ':')
          break;
      use (i);
    }
}
