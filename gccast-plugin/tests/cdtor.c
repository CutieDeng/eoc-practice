/* Static constructors and destructors on Darwin (TARGET_DTORS_FROM_CXA_ATEXIT):
   the IPA cdtor pass (ipa_cdtor_merge) registers the destructors with
   __cxa_atexit in a new constructor _sub_I_65535_0 and calls all
   constructors of one priority from another new function
   _sub_I_65535_1; the new functions are gimplified, lowered and run
   through the early passes when they are added, the old constructor is
   inlined into its caller (DECL_DISREGARD_INLINE_LIMITS).  */
static int state;
static int slot;

static void on_load (void) __attribute__ ((constructor));
static void on_unload (void) __attribute__ ((destructor));

/* Called once, from on_load: inlined into on_load, which is inlined into
   _sub_I_65535_1 in the same inline transform (nested inline edges).  */
static int pick (int *p)
{
  if (*p)
    return 1;
  *p = 2;
  return 0;
}

static void on_load (void)
{
  if (!state)
    state = pick (&slot) + 1;
}

static void on_unload (void)
{
  state = 0;
}

int get_state (void)
{
  return state;
}
