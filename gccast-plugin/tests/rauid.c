/* reassoc: statement numbering (gimple_uid) of statements the serial
   rewrite inserts after their insertion point (insert_stmt_after); an
   initializer *(p + CST) gimplified to MEM_REF <p, CST>; slsr's
   integer_one_node in a unit without a plain int.  */
unsigned u1 (unsigned *p, unsigned a, unsigned b, unsigned c) { unsigned t = a * 3 + b * 5; t = t + c * 7; unsigned x = p[0]; return t + x; }
unsigned u12 (unsigned c, unsigned b, unsigned a, unsigned *p) { unsigned t = a * 3 + b * 5; t = t + c * 7; unsigned x = p[0]; return t + x; }
unsigned u13 (unsigned *p, unsigned a, unsigned b, unsigned c) { unsigned t = a * 3 + b * 5; unsigned x = p[0]; t = t + x; unsigned y = p[1]; return t + y + c; }
unsigned u24 (unsigned c, unsigned b, unsigned a, unsigned *p) { unsigned t = a * 3 + b * 5; unsigned x = p[0]; t = t + x; unsigned y = p[1]; return t + y + c; }
unsigned u25 (unsigned *p, unsigned a, unsigned b, unsigned c) { unsigned t = a + b; t = t + c; unsigned x = p[1] * 9; t = t + x; unsigned y = p[2]; return t + y; }
unsigned u36 (unsigned c, unsigned b, unsigned a, unsigned *p) { unsigned t = a + b; t = t + c; unsigned x = p[1] * 9; t = t + x; unsigned y = p[2]; return t + y; }
unsigned u40 (unsigned a, unsigned b) { unsigned t = a + 5; return t * b; }
