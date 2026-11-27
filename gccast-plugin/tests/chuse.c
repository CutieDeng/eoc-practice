/* ch2's region VN (GCC >= 14 eliminates the copied header PHIs to names
   from outside the region): the copied condition argc_X != 0 becomes
   argc_N != 0 with argc_N = argc + -1.  match.pd's X + C1 != C2 ->
   X != C2 - C1 needs single_use (argc_N), counted on the use lists while
   the eliminated copy PHI is still there (to_remove runs at the end):
   two uses, so the condition stays argc_N != 0.  */
extern int match (int);
extern void use (int);

int scan (int argc)
{
  int v = 0;
  --argc;
  while (argc)
    {
      if (match (argc))
        {
          v += 3;
          --argc;
        }
      else
        return 1;
    }
  use (v);
  return 0;
}
