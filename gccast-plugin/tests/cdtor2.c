/* Two static constructors and no destructor: ipa_cdtor_merge builds one
   function _sub_I_65535_0 calling both in DECL_UID order; each loses
   DECL_STATIC_CONSTRUCTOR and is inlined into it.  */
static int a, b;

static void first (void) __attribute__ ((constructor));
static void second (void) __attribute__ ((constructor));

static void second (void)
{
  b = a + 2;
}

static void first (void)
{
  a = 1;
}

int sum (void)
{
  return a + b;
}
