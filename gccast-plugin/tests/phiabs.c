/* The match.pd (cmp @0 zerop) group through match_simplify_replacement
   with the negation moved before the condition: A >=/> 0 ? A : -A -> abs,
   A <=/< 0 ? A : -A -> -abs (absu).  dom2 (GCC 15) exports the ranges
   of the ABS_EXPR / ABSU_EXPR results (operator_abs / operator_absu).  */

int a1 (int a) { int r = a; if (a < 0) r = -a; return r; }
int a2 (int a) { int r = a; if (a > 0) r = -a; return r; }

/* bounded operands: abs of [-5, 3] -> [0, 5]; absu of [-10, -2] -> [2, 10]
   (the swapped bounds).  */
int a5 (int a) { if (a < -5 || a > 3) return 0; int r = a; if (a < 0) r = -a; return r; }
int a6 (int a) { if (a > -2 || a < -10) return 0; int r = a; if (a > 0) r = -a; return r; }
