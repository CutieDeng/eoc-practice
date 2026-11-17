/* What real C sources exercise before the optimizers: the cgraph analysis
   order (an unused static inline is never gimplified; a static callee is
   gimplified after its caller, which shows in the tmp_var_id_num of
   create_tmp_var_name), static locals and __func__, pointer-to-function
   parameter types, and the evaluation order of call arguments.  */
int g (int);
int h (int);
int k (int, int);

static inline int unused (char *q) { return *q++; }
static int callee (char *q) { char c = *q++; return c + *q; }
static int cb (char *q) { return *q++; }

int caller (char *s) { int r = callee (s); return r + *s++; }
int (*getcb (void)) (char *) { return cb; }
int counter (void) { static int n = 3; return n++; }
const char *name (void) { return __func__; }
int apply (int (*fp) (int), int x) { return fp (x); }
int args (int a, int b) { return k (g (a), h (b)); }
