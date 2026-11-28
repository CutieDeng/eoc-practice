/* forwprop: a switch index cast replaced by its operand stays (GCC >= 14
   queues a statement's old uses for simple DCE only when fold_stmt changed
   it); strlen of a loaded pointer gets the range [0, PTRDIFF_MAX - 2]
   because get_range_strlen fails on the load */
extern void a (void);
extern void b (void);
extern unsigned long strlen (const char *);
struct s { char *name; char buf[8]; };
char *gp;
char *tab[4];

int
f (char **argv, int j)
{
  switch (argv[j][1])
    {
    case 'b': a (); break;
    case 'd': b (); break;
    case 'x': a (); b (); break;
    }
  return 0;
}

/* MEM_REF load */
unsigned long
g (char **argv, int j)
{
  unsigned long n = strlen (argv[j]);
  if (n > 1)
    a ();
  return n;
}

/* COMPONENT_REF load of a pointer field */
unsigned long
h (struct s *p)
{
  return strlen (p->name) + 1;
}

/* a global pointer */
unsigned long
k (void)
{
  return strlen (gp) + 2;
}

/* ARRAY_REF of an array of pointers */
unsigned long
m (int i)
{
  return strlen (tab[i]) + 3;
}
