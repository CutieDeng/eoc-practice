/* Immediate-use order after a partial operand update: loop header
   copying (ch2) renames the loop's names in the body through update_ssa,
   whose maybe_replace_use relinks only the replaced operand (SET_USE),
   so the call's use of F keeps its place behind the condition's; modref2
   walks F's uses in that order.  */
#include <assert.h>

typedef struct S { struct S *next; } S;

S *
del (S *head, void (*f) (void *))
{
  assert (f);
  while (head)
    {
      S *n = head->next;
      f (head);
      head = n;
    }
  return 0;
}
