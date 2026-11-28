#!/bin/bash
# build-genmatch.sh VER GCC_GIT WORKDIR: build GCC VER's genmatch (and the generated cfn-operators.pd)
# from the release tag, as an oracle for gcc-match (genmatch -vv prints the
# lowered patterns and the decision tree).  Sources come from git archive of
# the tag (the clone is not modified); the target is a cross aarch64-linux-gnu
# configuration because genmatch is target independent and GCC 12 has no
# aarch64-darwin port.
set -euo pipefail
V=$1
GIT=${2:?usage: build-genmatch.sh VER GCC_GIT WORKDIR}
ROOT=${3:?usage: build-genmatch.sh VER GCC_GIT WORKDIR}; mkdir -p "$ROOT"; ROOT=$(cd "$ROOT" && pwd)
SRC=$ROOT/src-$V
BLD=$ROOT/build-$V
if [ ! -f "$SRC/gcc/genmatch.cc" ]; then
  rm -rf "$SRC"; mkdir -p "$SRC"
  git -C "$GIT" archive "releases/gcc-$V" -- . ':!gcc/testsuite' ':!libstdc++-v3/testsuite' ':!libgomp/testsuite' | tar -x -C "$SRC"
fi
mkdir -p "$BLD"; cd "$BLD"
if [ ! -f config.status ]; then
  "$SRC/configure" --target=aarch64-linux-gnu --enable-languages=c --disable-bootstrap --disable-multilib --disable-nls \
    --with-gmp=/opt/homebrew/opt/gmp --with-mpfr=/opt/homebrew/opt/mpfr --with-mpc=/opt/homebrew/opt/libmpc
fi
make -j8 all-build-libiberty all-build-libcpp configure-gcc
make -j8 -C gcc build/genmatch cfn-operators.pd
ls -la gcc/build/genmatch gcc/cfn-operators.pd
