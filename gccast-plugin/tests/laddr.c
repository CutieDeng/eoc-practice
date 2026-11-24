/* pass_laddress: an ADDR_EXPR assignment whose address is not invariant
   (_7 = &c->vals[i], still used by two loads after forwprop) is lowered
   through get_inner_reference: the variable offset ((sizetype) i + 1) * 4
   (the field offset folded into the index) is gimplified before it and
   the assignment becomes _7 = c + off.  A constant-offset address and an
   invariant one are left alone.  */
extern void report (int);
extern int verbose;

struct cfg { int n; int vals[8]; };

static void show_item (const int *p, int i)
{
  if (verbose)
    report (i);
  report (p[0]);
  report (p[1] + i);
}

static void show_cfg (const struct cfg *c)
{
  for (int i = 0; i < c->n; i++)
    show_item (&c->vals[i], i);
  report (c->n);
}

void show (const struct cfg *c)
{
  report (0);
  show_cfg (c);
  report (-1);
}

int grid[4][6];

void touch (int r, int k, int *out)
{
  int *row = &grid[r][k];
  out[0] = row[0];
  out[1] = row[2];
  out[2] = *(&grid[1][2] + k);
}
