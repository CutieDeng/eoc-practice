/* pass_waccess's pointer_query (pointer-query.cc) as the late instance
   (waccess3) dumps it: the cache and the counters accumulated over the
   functions.  Repeated queries of a name (cache hits), a PHI of pointers
   (access_ref::get_ref / merge_ref; q7: an argument loaded from memory,
   which only merge_ref caches), a member array of a local struct
   (handle_component_ref), a local array (handle_decl), a malloc result
   (gimple_call_alloc_size), strcpy's source-then-destination order.  */
typedef __SIZE_TYPE__ size_t;
extern void *malloc (size_t);
extern char *strcpy (char *, const char *);
extern void *memcpy (void *, const void *, size_t);
extern void use (char *);
struct T { int n; char name[16]; };

void q1 (char *d, const char *s) { strcpy (d, s); strcpy (d, s); }
void q2 (char *a, char *b, int c, const char *s) { char *p = c ? a : b; strcpy (p, s); }
int q3 (const char *s) { struct T t; t.n = 1; strcpy (t.name, s); use (t.name); return t.n; }
void q4 (const char *s) { char *p = malloc (16); if (p) { strcpy (p, s); use (p); } }
void q5 (const char *s) { char buf[32]; strcpy (buf, s); use (buf); }
void q6 (char *d, const char *s, size_t n) { memcpy (d + 2, s, n); memcpy (d, s + 1, n); }
void q7 (char **pp, char *b, int c, const char *s) { char *p = c ? *pp : b; strcpy (p, s); }
