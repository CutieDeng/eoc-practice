/* remove_unused_locals: the clobbers of unused locals go in one walk; two
   compound literal temporaries whose clobbers are adjacent */
typedef struct R { int num, den; } R;
struct C { R tb; R fr; int w; };
extern struct C *mk (void);
extern void use (struct C *);
void f (void)
{
  struct C *c = mk ();
  c->tb = (R){1, 25};
  c->fr = (R){25, 1};
  use (c);
}
