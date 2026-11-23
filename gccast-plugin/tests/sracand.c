/* IPA inline size estimates with "op not sra candidate" (GCC >= 14,
   load_or_store_of_ptr_parameter / points_to_possible_sra_candidate_p):
   the store through the pointer parameter does not count when the call
   passes the address of a local, so inlining init_obj into both callers
   no longer grows the unit (GCC 12 keeps the calls).  */
#include <stdio.h>
extern void *mk (void);
extern int use (void *);

static int init_obj (void **obj)
{
  if (!(*obj = mk ()))
    {
      fprintf (stderr, "Could not allocate\n");
      return -12;
    }
  return 0;
}

int first (int n)
{
  void *o;
  int e = init_obj (&o);
  if (e < 0)
    return e;
  return use (o) + n;
}

int second (int n)
{
  void *o;
  int e = init_obj (&o);
  if (e < 0)
    return e;
  return use (o) - n;
}

static int init_obj2 (void **obj)
{
  if (!(*obj = mk ()))
    {
      fprintf (stderr, "Could not allocate\n");
      return -12;
    }
  return 0;
}

int through_param (void **slot, int n)
{
  int e = init_obj2 (slot);
  return e + n;
}

int through_param2 (void **slot, int n)
{
  int e = init_obj2 (slot);
  return e - n;
}
