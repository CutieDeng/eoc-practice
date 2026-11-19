/* dump_generic_node COMPONENT_REF on a MEM_REF base: p->f only when the
   pointer's type and the MEM_REF offset type agree; a void * pointer
   whose cast was propagated away prints MEM[(struct B *)p].f */
struct B { char *ptr; unsigned long size; };
extern void use (unsigned long);

int f (void *opaque, int n)
{
  struct B *bd = (struct B *) opaque;
  use (bd->size);
  bd->size -= n;
  return 0;
}

int g (struct B *bd, int n)
{
  use (bd->size);
  bd->size -= n;
  return 0;
}
