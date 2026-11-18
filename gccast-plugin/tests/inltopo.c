/* Callees declared by prototypes and defined after their callers: the
   early passes run in do_per_function_toporder's order (callees first,
   ipa_reverse_postorder over the callers), so modref / pure-const see
   the callees' summaries; the inliner takes the definition's parameters
   (the call refers to the prototype's snapshot) and substitutes the
   invariant address.  o1-test stops at modref2 (IPA modref summary
   propagation not ported).  */
static int g[4];
static void clr (int (*p)[4]);
static int sum (int (*p)[4]);
void use (void) { clr (&g); }
int use2 (void) { return sum (&g); }
static void clr (int (*p)[4]) { for (int i = 0; i < 4; i++) (*p)[i] = 0; }
static int sum (int (*p)[4]) { int s = 0; for (int i = 0; i < 4; i++) s += (*p)[i]; return s; }
