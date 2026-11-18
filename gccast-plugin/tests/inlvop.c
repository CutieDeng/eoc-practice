/* Inlining a callee whose body reads or writes memory in a loop:
   remap_gimple_stmt clears the copied virtual operands and update_ssa
   renames them after the real names (rename_vops: existing virtual names
   and PHIs stay, a new virtual PHI first, then the copies' VDEFs); the
   invariant address argument replaces the parameter; modref2's past
   summaries after ipa_merge_modref_summary_after_inlining.  */
static int g[4];
static void clr (int (*p)[4]) { for (int i = 0; i < 4; i++) (*p)[i] = 0; }
static int sum (int (*p)[4]) { int s = 0; for (int i = 0; i < 4; i++) s += (*p)[i]; return s; }
void use (void) { clr (&g); }
int use2 (void) { return sum (&g); }
