/* A constructor and a destructor that only store: after on_load is
   inlined into _sub_I_65535_1 its early modref summary is gone (the
   insertion hook drops the optimization summary of a function added
   during IPA), so modref2 prints no past summary for it.  */
static int state;

static void on_load (void) __attribute__ ((constructor));
static void on_unload (void) __attribute__ ((destructor));

static void on_load (void)
{
  state = 1;
}

static void on_unload (void)
{
  state = 0;
}

int get_state (void)
{
  return state;
}
