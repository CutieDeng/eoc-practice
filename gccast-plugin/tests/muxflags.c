/* Edge probabilities that round to 0 in REG_BR_PROB_BASE print as
   [0.00%] (dump_probability applies its 0.01% minimum only when
   to_reg_br_prob_base is nonzero): after jump threading in dom2,
   update_profile leaves the edge of the write_a path to the trailer with
   a probability of a few units in 2^27.  The control flow of mux.c main
   (codec flags, open helpers inlined once, one interleaving step), with
   external stubs.  dce3 walks the dominator tree GCC kept from earlier
   passes (son order from in-place updates), which is not modelled, so the
   SSA free-list order differs from dom3 on: the fixture stops there.  */
struct fmt { int vcodec, acodec, flags; };
extern struct fmt *get_fmt (void);
extern void add_stream (int);
extern int open_codec (int);
extern void die (const char *) __attribute__ ((noreturn));
extern int write_v (void), write_a (void), cmp_ts (void);
extern void dump (void), close_s (int), trailer (void);

static void open_video (void)
{
  if (open_codec (1) < 0)
    die ("video");
  if (open_codec (3) < 0)
    die ("frame");
}

static void open_audio (void)
{
  if (open_codec (2) < 0)
    die ("audio");
  if (open_codec (4) < 0)
    die ("resampler");
}

int main_like (void)
{
  int have_video = 0, have_audio = 0;
  int encode_video = 0, encode_audio = 0;
  struct fmt *fmt = get_fmt ();
  if (fmt->vcodec)
    {
      add_stream (fmt->vcodec);
      have_video = 1;
      encode_video = 1;
    }
  if (fmt->acodec)
    {
      add_stream (fmt->acodec);
      have_audio = 1;
      encode_audio = 1;
    }
  if (have_video)
    open_video ();
  if (have_audio)
    open_audio ();
  dump ();
  if (encode_video && (!encode_audio || cmp_ts () <= 0))
    encode_video = !write_v ();
  else if (encode_audio)
    encode_audio = !write_a ();
  if (encode_video | encode_audio)
    dump ();
  trailer ();
  if (have_video)
    close_s (1);
  if (have_audio)
    close_s (2);
  if (!(fmt->flags & 1))
    close_s (3);
  return 0;
}
