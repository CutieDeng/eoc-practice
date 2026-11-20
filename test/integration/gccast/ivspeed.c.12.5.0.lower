
;; Function hot_loop (hot_loop, funcdef_no=3, decl_uid=4624, cgraph_uid=4, symbol_order=3)

int hot_loop (int n)
{
  int i;
  int s;
  int D.4649;
  int D.4648;

  s = 0;
  i = 0;
  goto <D.4631>;
  <D.4630>:
  D.4648 = get (i);
  s = D.4648 + s;
  i = i + 1;
  <D.4631>:
  if (i < n) goto <D.4630>; else goto <D.4628>;
  <D.4628>:
  D.4649 = s;
  goto <D.4650>;
  <D.4650>:
  return D.4649;
}



;; Function main (main, funcdef_no=4, decl_uid=4634, cgraph_uid=5, symbol_order=4)

int main (int argc, char * * argv)
{
  int i;
  int err;
  int n;
  int D.4653;

  _1 = argv + 8;
  _2 = *_1;
  n = atoi (_2);
  err = 0;
  if (argc <= 1) goto <D.4651>; else goto <D.4652>;
  <D.4651>:
  D.4653 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4670>;
  <D.4652>:
  _3 = get (-1);
  if (_3 < 0) goto <D.4654>; else goto <D.4655>;
  <D.4654>:
  D.4653 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4670>;
  <D.4655>:
  _4 = get (-2);
  if (_4 < 0) goto <D.4656>; else goto <D.4657>;
  <D.4656>:
  D.4653 = 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4670>;
  <D.4657>:
  _5 = get (-3);
  if (_5 < 0) goto <D.4658>; else goto <D.4659>;
  <D.4658>:
  D.4653 = 4;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4670>;
  <D.4659>:
  i = 0;
  goto <D.4646>;
  <D.4645>:
  err = get (i);
  if (err < 0) goto <D.4660>; else goto <D.4661>;
  <D.4660>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.4661>:
  _6 = i + 1;
  err = get (_6);
  if (err < 0) goto <D.4662>; else goto <D.4663>;
  <D.4662>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.4663>:
  goto <D.4643>;
  <D.4644>:
  put (err);
  <D.4643>:
  _7 = i + 2;
  err = get (_7);
  if (err >= 0) goto <D.4644>; else goto <D.4642>;
  <D.4642>:
  if (err == -35) goto <D.4664>; else goto <D.4665>;
  <D.4664>:
  // predicted unlikely by continue predictor.
  goto <D.4641>;
  <D.4665>:
  if (err == -541478725) goto <D.4666>; else goto <D.4667>;
  <D.4666>:
  goto <D.4640>;
  <D.4667>:
  if (err < 0) goto <D.4668>; else goto <D.4669>;
  <D.4668>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.4669>:
  <D.4641>:
  i = i + 1;
  <D.4646>:
  if (i < n) goto <D.4645>; else goto <D.4640>;
  <D.4640>:
  D.4653 = 0;
  goto <D.4670>;
  fail:
  put (err);
  D.4653 = 1;
  goto <D.4670>;
  D.4653 = 0;
  goto <D.4670>;
  <D.4670>:
  return D.4653;
}


