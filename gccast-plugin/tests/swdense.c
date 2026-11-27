int g (int);

/* the case values of xusb.c:1137: 11 cases, range 23 */
int
f1 (int c)
{
  switch (c)
    {
    case 'b': return g (1);
    case 'd': return g (2);
    case 'h': return g (3);
    case 'i': return g (4);
    case 'j': return g (5);
    case 'k': return g (6);
    case 'l': return g (7);
    case 'p': return g (8);
    case 's': return g (9);
    case 'w': return g (10);
    case 'x': return g (11);
    default: return 0;
    }
}

/* 16 consecutive cases */
int
f2 (int c)
{
  switch (c)
    {
    case 0: return g (10);
    case 1: return g (11);
    case 2: return g (12);
    case 3: return g (13);
    case 4: return g (14);
    case 5: return g (15);
    case 6: return g (16);
    case 7: return g (17);
    case 8: return g (18);
    case 9: return g (19);
    case 10: return g (20);
    case 11: return g (21);
    case 12: return g (22);
    case 13: return g (23);
    case 14: return g (24);
    case 15: return g (25);
    default: return -1;
    }
}
