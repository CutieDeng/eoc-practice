/* The IPA stage between release_ssa and fixup_cfg3 (shapes from libltdl
   slist.c).  ipa_fn_summary_generate analyzes every function with
   loop_optimizer_init (LOOPS_NORMAL), creating preheaders and simple
   latches that fixup_cfg3 shows; inline_transform runs execute_fixup_cfg
   (and its CFG cleanup) for every function, with no dump file, so
   fixup_cfg3 has nothing left to remove.  fail stands in for Darwin's
   assert (__assert_rtn).  */
struct L { struct L *next; void *data; };
typedef void *cb_t (struct L *, void *);
extern void fail (const char *, const char *, int, const char *) __attribute__ ((noreturn, cold));
#define check(e) (__builtin_expect (!(e), 0) ? fail (__func__, "ipaloop.c", __LINE__, #e) : (void) 0)

void *
find (struct L *l, cb_t *f, void *d)
{
  void *r = 0;
  check (f);
  for (; l; l = l->next)
    {
      r = (*f) (l, d);
      if (r)
        break;
    }
  return r;
}

struct L *
concat (struct L *head, struct L *tail)
{
  struct L *last;
  if (!head)
    return tail;
  last = head;
  while (last->next)
    last = last->next;
  last->next = tail;
  return head;
}

void *
each (struct L *l, cb_t *f, void *d)
{
  void *r = 0;
  check (f);
  while (l)
    {
      struct L *next = l->next;
      r = (*f) (l, d);
      if (r)
        break;
      l = next;
    }
  return r;
}

int
count (struct L *l)
{
  int n = 0;
  for (; l; l = l->next)
    n++;
  return n;
}
