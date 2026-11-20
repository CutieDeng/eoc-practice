/* finite_p of loops and modref's finiteness check (ipa-modref.cc
   analyze, ipa-pure-const.cc finite_function_p): the analysis walk stops
   once the summary is no longer useful (useful_p (ecf, false)), and then
   finite_function_p, which sets loop->finite_p on every loop it proves
   finite, is not called; frames' loops get finite_p only from lim2's
   finite_loop_p (15.2 dumps the "Assume loop N to be finite" line when
   finite_p is already set).  zc: a counted loop with a call, whose IPA
   summary stays useful, so the IPA analysis marks its loop finite */
struct F { short *data; int n; int ch; };
extern int writable (struct F *);
extern void encode (struct F *);
extern void die (void);
void frames (struct F *f, float tincr)
{
  float t = 0;
  for (int i = 0; i < 200; i++)
    {
      if (writable (f) < 0)
        die ();
      short *s = f->data;
      for (int j = 0; j < f->n; j++)
        {
          s[2 * j] = (int) (t * 10000);
          for (int k = 1; k < f->ch; k++)
            s[2 * j + k] = s[2 * j];
          t += tincr;
        }
      encode (f);
    }
}

extern void g (void);
void zc (int *p)
{
  for (int i = 0; i < 100; i++)
    {
      p[i] = 0;
      g ();
    }
}
extern void h (void);
int zf (const int *q, short **pp, int n)
{
  int t = 0;
  short *s = *pp;
  for (int i = 0; i < n; i++)
    {
      t += q[i];
      s[2 * i] = (short) t;
      s[2 * i + 1] = s[2 * i];
      h ();
    }
  return t;
}

/* frames' body with a read-only pointer parameter: its EAF flags give the
   IPA summary arg_flags (analyze_parms runs before the walk), so the
   summary stays useful and the loops are marked finite */
void named (const char *name, struct F *f)
{
  for (int i = 0; i < 25; i++)
    {
      if (writable (f) < 0)
        die ();
      short *s = f->data;
      for (int j = 0; j < f->n; j++)
        s[2 * j + 1] = s[2 * j] + i;
      encode (f);
    }
  if (name[0] == 'x')
    die ();
}
