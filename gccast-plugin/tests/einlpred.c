/* ipa-fnsummary's nonconst predicates (will_be_nonconstant_predicate,
   12.5 and 15.2 alike): a statement whose operands are parameters or
   names with a known predicate is accounted under "one of these
   parameters changed"; estimating the inlined size at a call, an
   is_gimple_min_invariant argument makes its condition false, so the
   statement does not count.  mix's arithmetic (11 statements) fits the
   early inliner's growth limit only when its arguments are constants:
   all3 inlines it, none keeps the call; pick's PHI result takes the
   predicate of its arguments and of the controlling condition
   (phi_result_unknown_predicate / predicate_for_phi_result).  */
extern void out (int);

static inline int mix (int a, int b, int c)
{
  int t = (a >> 3) ^ (b << 2);
  int u = (c * 5) + (a & 7);
  int v = (t | u) - (b >> 1);
  return (v ^ (c << 3)) + (a - c);
}

static inline int pick (int a, int b)
{
  int r;
  if (a)
    r = b + 1;
  else
    r = b - 1;
  int w = ((r * 3) ^ (r >> 2)) + ((r << 5) | (r & 9)) - (r ^ 77);
  return (w * r) ^ (w >> r) ^ (r - 11);
}

void all3 (void) { out (mix (3, 4, 5)); }

void none (int x, int y, int z) { out (mix (x, y, z)); }

void some (int x) { out (mix (x, 4, 5)); }

void pk1 (void) { out (pick (1, 2)); }

void pk2 (int x) { out (pick (x, 2)); }
