/* pass_ch when the loop is optimized for size (a cold function):
   GCC 12 copies the header only when entry_loop_condition_is_static;
   GCC 15 starts with a header-copy limit of 0, so only zero-cost
   (static / invariant) exits are copied */
extern int get (int);
extern void put (int);

__attribute__((cold)) int cold_loop (int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += get (i);
  return s;
}

__attribute__((cold)) int cold_const (void)
{
  int s = 0;
  for (int i = 0; i < 10; i++)
    s += get (i);
  return s;
}

__attribute__((cold)) void cold_guard (int n)
{
  if (n <= 0)
    return;
  for (int i = 0; i < n; i++)
    put (get (i));
}

__attribute__((cold)) void cold_inv (int n, int m)
{
  for (int i = 0; i < n && m > 3; i++)
    put (i);
}

int hot_loop (int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += get (i);
  return s;
}
