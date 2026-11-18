/* gimple_call_fnspec of library builtins (builtin_fnspec, attr-fnspec.h)
   in modref: process_fnspec's per-argument loads and stores (sizes from a
   size argument), gimple_call_arg_flags / gimple_call_return_flags in the
   EAF analysis, and what IPA propagation keeps for such a call
   (propagate_unknown_call, the late modref's past summary);
   builtin_safe_for_const_function_p (prefetch) in modref and pure-const.
   The results of these calls are not used where the ranger would give
   them a range, and pass_waccess's pointer_query is not ported.  */
typedef __SIZE_TYPE__ size_t;
struct S { struct S *next; void *data; };
extern int strcmp (const char *, const char *);
extern void *memchr (const void *, int, size_t);
extern void *memset (void *, int, size_t);
extern void *memcpy (void *, const void *, size_t);
extern void free (void *);

int f1 (const char *a, const char *b) { return strcmp (a, b) == 0; }
const void *f2 (const char *s, size_t n) { return memchr (s, 'x', n); }
void f3 (char *p, size_t n) { memset (p, 0, n); }
void f4 (char *p) { memset (p + 4, 1, 40); }
void f5 (char *d, const char *s, size_t n) { memcpy (d, s, n); }
void *f6 (struct S *s) { void *d = 0; if (s) { d = s->data; free (s); } return d; }
int f7 (const int *p, int i) { __builtin_prefetch (p + i); return i; }
void *f8 (void *d, const void *s, size_t n) { return memcpy (d, s, n); }
