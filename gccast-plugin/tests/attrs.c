/* attribute arguments in dump_function_to_file's __attribute__ line */
extern void use (int);

int f_arr (int argc, char *argv[])
{
  use (argc);
  return argv[0] != 0;
}

int f_bound (const int a[4], int i)
{
  return a[i & 3];
}

int f_vla (int n, int a[n])
{
  return a[n - 1];
}

__attribute__ ((format (printf, 1, 2))) void f_fmt (const char *fmt, ...)
{
  use (fmt[0]);
}

__attribute__ ((noinline, nonnull (1))) int f_nn (const int *p)
{
  return *p + 1;
}

int main (int argc, char **argv)
{
  int x = 3;
  return f_nn (&x) + f_arr (argc, argv);
}
