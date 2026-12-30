// 命令の数、呼び出しの深さ、テーブルの上限を確かめる関数です。命令の数は、ここの C ではなく、できた limits.wasm の命令で数えます。
#define EXPORTED(name) __attribute__((export_name(name)))

static char room[4096];
static __externref_t table[0];

EXPORTED("loop") int loop(int times) {
#pragma clang loop unroll(disable)
  for (int i = 0; i < times; i++) __asm__ volatile("");
  return times;
}

// 最適化で、繰り返しに変わらないようにします
EXPORTED("deep") __attribute__((optnone, noinline)) int deep(int depth) {
  return depth <= 1 ? 1 : 1 + deep(depth - 1);
}

EXPORTED("fill") int fill(int length) {
  __builtin_memset(room, 7, length);
  __asm__ volatile("" : : "r"(room) : "memory");
  return length;
}

EXPORTED("widen") int widen(int more) {
  return __builtin_wasm_table_grow(table, __builtin_wasm_ref_null_extern(), more);
}
