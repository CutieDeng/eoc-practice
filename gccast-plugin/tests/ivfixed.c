/* ivopts with addresses of fixed-address objects (static or external
   variables): addr_to_parts moves &ARRAY to the symbol part
   (move_fixed_address_to_symbol); aarch64 refuses a symbolic address,
   so create_mem_ref merges the symbol into the base, and with a scaled
   index and a constant offset adds the offset to the base
   (add_offset_to_base).  get_address_cost puts the symbol back into the
   invariant part, which is then not a simple invariant.  */
int g[64];
static int s[64];
extern int e[64];

long sum_g (int n)
{
  long t = 0;
  for (int i = 0; i < n; i++)
    t += g[i];
  return t;
}

void fill_s (int n)
{
  for (int i = 0; i < n; i++)
    s[i + 2] = i;
}

long pairs_e (int n)
{
  long t = 0;
  for (int i = 1; i < n; i++)
    t += e[i] + e[i - 1];
  return t;
}

int get_s (int k)
{
  return s[k];
}
