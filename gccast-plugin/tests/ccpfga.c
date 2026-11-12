int g (int);
_Bool h1 (_Bool b, int f) { _Bool c = 0; if (f) c = 0; _Bool t = b == c; return t; }
_Bool h2 (_Bool b, int f) { _Bool c = 1; if (f) c = 1; _Bool t = b != c; return t; }
_Bool h3 (_Bool b, int f) { _Bool c = 1; if (f) c = 1; _Bool t = b == c; return t; }
