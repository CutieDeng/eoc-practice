/* A destructor alone: the __cxa_atexit registration becomes the only
   constructor, a group of one, so no calling function is built
   (have_ctors_dtors).  */
static int open_count;

static void finish (void) __attribute__ ((destructor));

static void finish (void)
{
  open_count = 0;
}

void opened (void)
{
  open_count++;
}
