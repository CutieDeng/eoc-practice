/* evaluate_stmt's calls in CCP: allocation functions return 16-byte
   aligned pointers (a CONSTANT 0 with the low bits known), so a copy of
   the result keeps that value instead of becoming a copy lattice value
   (no copy propagation into the return).  */
#include <stdlib.h>
#include <string.h>

typedef struct S { struct S *next; const void *userdata; } S;

S *box (const void *u) { S *item = (S *) malloc (sizeof *item); if (item) { item->next = 0; item->userdata = u; } return item; }
int *cbox (int n) { int *p = (int *) calloc (n, sizeof *p); if (p) p[0] = n; return p; }
char *sdup (const char *s) { char *d = strdup (s); if (d) d[0] = 'x'; return d; }
void *aal (void) { void *p = aligned_alloc (64, 128); if (p) *(char *) p = 0; return p; }
