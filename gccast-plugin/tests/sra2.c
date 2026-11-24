/* Early SRA (tree-sra.cc): replacements named after a named base
   (r$x, make_fancy_name) and SR.N for an artificial one, the copy into
   the return temporary ("Removing load"), the clobber of a fully
   scalarized variable removed, a parameter read twice (grp_hint) whose
   replacements are loaded at function entry
   (initialize_parameter_reductions), an empty constructor turned into
   zero stores of the replacements, and an aggregate copy between two
   candidates (load_assign_lhs_subreplacements).  A replacement with a
   fancy name still takes a tmp-var number (create_tmp_var "SR"), seen in
   the SR.N of the artificial temporary in set_two after them.  */
struct pt { int x, y; };
extern void sink (int);

struct pt flip (struct pt q)
{
  struct pt r;
  r.x = q.y;
  r.y = q.x;
  return r;
}

int sum_param (struct pt p)
{
  return p.x * p.x + p.y * p.y;
}

int zero_init (int a)
{
  struct pt s = { 0 };
  s.y = a;
  sink (s.x);
  return s.x + s.y;
}

int copy_pair (int a, int b)
{
  struct pt u, v;
  u.x = a;
  u.y = b;
  sink (u.x);
  v = u;
  sink (v.y);
  return v.x;
}

struct two { struct pt a, b; };

void set_two (struct two *t, struct pt *p)
{
  *t = (struct two){ *p, { 1, 2 } };
}
