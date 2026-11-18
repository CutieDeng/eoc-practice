/* The match.pd (cmp @0 zerop) group through match_simplify_replacement
   with the negation moved before the condition: A >=/> 0 ? A : -A -> abs,
   A <=/< 0 ? A : -A -> -abs (absu).  o1-test stops at dom2: its range
   export needs the ABS_EXPR / ABSU_EXPR range operators (not ported).  */

int a1 (int a) { int r = a; if (a < 0) r = -a; return r; }
int a2 (int a) { int r = a; if (a > 0) r = -a; return r; }
