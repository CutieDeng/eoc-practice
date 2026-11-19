/* execute_update_addresses_taken after IPA inlining relinks every use of
   the statements that read memory, in block order: the immediate-use
   order of ARGV seen by modref2's EAF analysis */
extern void use (const char *);
extern int next (void);
extern const char *names[4];

static int pick (const char **out)
{
  for (int i = 0; i < 4; i++)
    if (next () == i)
      {
        *out = names[i];
        return 0;
      }
  return -1;
}

int main (int argc, char **argv)
{
  const char *name;
  if (argc < 3)
    {
      use (argv[0]);
      return 1;
    }
  const char *a = argv[1];
  const char *b = argv[2];
  if (pick (&name) < 0)
    return 2;
  use (a);
  use (b);
  use (name);
  return 0;
}
