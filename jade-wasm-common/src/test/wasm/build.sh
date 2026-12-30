#!/bin/sh
# ここの C のソースから、テストで使う .wasm を作り直します。clang 18 と wasm-ld が要ります。
set -eu
cd "$(dirname "$0")"

build() {
  name=$1
  shift
  clang --target=wasm32 -mcpu=mvp -O2 -Wall -Wextra -Werror -nostdlib -fno-builtin \
    -Wl,--no-entry -Wl,--strip-all -Wl,-z,stack-size=16384 "$@" \
    -o "../resources/$name.wasm" "$name.c"
}

build counter
build features -msign-ext -mnontrapping-fptoint -mbulk-memory -mreference-types -msimd128 \
  -mmultivalue -Xclang -target-abi -Xclang experimental-mv
build limits -mbulk-memory -mreference-types
build tail -mtail-call
