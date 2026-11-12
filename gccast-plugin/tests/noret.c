int g (int *);
void stop (void) __attribute__ ((noreturn));
void n1 (int f) { int a = f; g (&a); stop (); }
