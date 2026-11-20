/* match.pd's combinations of two comparisons of one X (X ==/!= C1 with
   X cmp C2, X </<=/>/>= C1 with X </<=/>/>= C2, under & and |), the
   value numbering of a copied loop header looking through definitions
   (the copied exit test folds), and DOM replacing a condition by an
   available comparison result */
extern unsigned long rd (char *);
extern int step (char *, unsigned long);
extern int ready (char *);
extern void work (char *);

void f_loop (char *buf)
{
  unsigned long n;
  int eof;
  do
    {
      n = rd (buf);
      eof = !n;
      while (n > 0 || eof)
        {
          int r = step (buf, n);
          n -= r;
          if (ready (buf))
            work (buf);
          else if (eof)
            break;
        }
    }
  while (!eof);
}

int f_eq_or (int x) { _Bool a = x == 3; _Bool b = x != 3; return a | b; }
int f_eq_and (int x) { _Bool a = x == 3; _Bool b = x < 5; return a & b; }
int f_eq_and0 (int x) { _Bool a = x == 3; _Bool b = x > 5; return a & b; }
int f_ne_and (int x) { _Bool a = x != 3; _Bool b = x > 7; return a & b; }
int f_ne_or (int x) { _Bool a = x != 3; _Bool b = x == 9; return a | b; }
int f_lt_or (int x) { _Bool a = x < 3; _Bool b = x > 1; return a | b; }
int f_lt_and (int x) { _Bool a = x < 3; _Bool b = x < 7; return a & b; }
int f_gt_or (int x) { _Bool a = x > 3; _Bool b = x > 7; return a | b; }
int f_disj (int x) { _Bool a = x < 2; _Bool b = x > 6; return a & b; }
int f_conv (int x) { _Bool a = x == 0; _Bool b = (unsigned) x != 0; return a | b; }
