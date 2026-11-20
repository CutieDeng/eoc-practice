/* The stack frame growth limit of IPA inlining (ipa-inline.cc
   caller_growth_limits, cfgexpand.cc estimated_stack_frame_size; 12.5
   and 15.2 alike): a function called once is not inlined when the
   caller's frame plus the callee's exceeds the caller's own frame grown
   by --param large-stack-frame-growth (1000%), the caller's current
   estimate and --param large-stack-frame (256).  The frame counts the
   locals that live in memory (arrays, addressable variables).  big is
   refused (8 + 1088 bytes), small, mid (a large caller frame) and tiny
   (200 bytes) are inlined */
extern void use (char *, int);
static int big (int a)
{
  char buf[1024];
  char b2[64];
  use (buf, a);
  use (b2, a);
  return buf[0] + b2[1];
}
static int small (int a)
{
  char buf[16];
  use (buf, a);
  return buf[0];
}
int caller (int x)
{
  char own[8];
  use (own, x);
  int r = small (x);
  r += big (x);
  return r + own[0];
}
static int mid (int a)
{
  char buf[300];
  use (buf, a);
  return buf[0];
}
int caller2 (int x)
{
  char own[512];
  use (own, x);
  return mid (x) + own[1];
}
static int tiny (int a)
{
  char buf[200];
  use (buf, a);
  return buf[2];
}
int caller3 (int x)
{
  return tiny (x) + 1;
}
