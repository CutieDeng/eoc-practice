/* FRE without TBAA (-fstrict-aliasing is off at -O1):
   - vn_reference_lookup_3 skips a possibly clobbering store that stores
     the value the load finds before it (an SSA value: one-hop lookup at
     the store's VUSE; a constant: the walk must end at that constant);
   - may_be_aliased: a static that is neither public nor address-taken
     cannot be reached through a pointer;
   - visit_phi's predicated equivalence (x == C on the edge) is GCC >= 13 */
extern void *mk (void);
extern void err (void);
extern void use (int);

struct A { int x; long long pts; };
struct B { void *p; long long next; };

void same_ssa (struct A *a, struct B *b)
{
  a->pts = b->next;
  b->next += 3;
}

int same_const (int *a, int *b)
{
  *a = 0;
  *b = 0;
  return *a;
}

int same_const3 (int *a, int *b, int *c)
{
  *a = 0;
  *b = 0;
  *c = 0;
  return *a;
}

int other_const (int *a, int *b)
{
  *a = 1;
  *b = 0;
  return *a;
}

static int *gp;
int *pg;
static int *ap;

void set_gp (int n) { gp = mk (); pg = mk (); use (n); }
int **addr_ap (void) { return &ap; }

int static_ptr (void)
{
  gp[0] = 1;
  return gp[1];
}

int public_ptr (void)
{
  pg[0] = 1;
  return pg[1];
}

int addressed_ptr (void)
{
  ap[0] = 1;
  return ap[1];
}

void *alloc_chk (int n)
{
  void *p = mk ();
  if (!p)
    {
      err ();
      return 0;
    }
  use (n);
  return p;
}
