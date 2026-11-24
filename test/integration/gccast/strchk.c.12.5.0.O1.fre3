
;; Function copies (copies, funcdef_no=0, decl_uid=3617, cgraph_uid=1, symbol_order=0)

void copies (int k)
{
  char * r;
  char * s;
  char tiny[4];
  char buf[64];

  <bb 2> [local count: 1073741824]:
  s_4 = src_of (k_2(D));
  __builtin_memcpy (&buf, "quit", 5);
  sink (&buf);
  __builtin___strcpy_chk (&buf, s_4, 64);
  sink (&buf);
  __builtin___memcpy_chk (&tiny, "toolong", 8, 4);
  sink (&tiny);
  __builtin_memcpy (s_4, "x", 2);
  __builtin_memcpy (&buf, "ab", 3);
  sink (&buf);
  __builtin_strncpy (&buf, s_4, 10);
  sink (&buf);
  __builtin_memcpy (&buf, "abc", 3);
  sink (&buf);
  __builtin___strncpy_chk (&buf, s_4, 100, 64);
  sink (&buf);
  r_21 = __builtin_memcpy (&buf, "hi", 3);
  sink (r_21);
  __builtin___memcpy_chk (&tiny, "abcd", 5, 4);
  sink (&tiny);
  __builtin___memcpy_chk (&tiny, "wxyz", 5, 4);
  sink (&tiny);
  __builtin_strncpy (&buf, s_4, 64);
  sink (&buf);
  __builtin_memcpy (&buf, "abc", 4);
  sink (&buf);
  __builtin_memset (&buf, 0, 64);
  sink (&buf);
  buf ={v} {CLOBBER(eol)};
  tiny ={v} {CLOBBER(eol)};
  return;

}


