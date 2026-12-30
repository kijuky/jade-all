// wiki の「WASM エージェントの移動プロトコル」の「使ってよい WASM の機能」を 1 つずつ使います。値が違えば、その機能の番号を返します。
#include <wasm_simd128.h>

static char from[256], to[256];
static __externref_t table[0];

typedef struct {
  int more, less;
} pair;

// 結果を 2 つ返します（multi-value）
__attribute__((noinline)) static pair around(int x) { return (pair){x + 1, x - 1}; }

__attribute__((export_name("f"))) int f(int x) {
  if ((signed char)(x + 200) != -15) return 1;
  if (__builtin_wasm_trunc_saturate_s_i32_f64(x * 1e30) != 0x7fffffff) return 2;
  from[200] = x;
  __builtin_memcpy(to, from, x + 200);
  if (to[200] != x) return 3;
  pair both = around(x);
  if (both.more != 42 || both.less != 40) return 4;
  __builtin_wasm_table_grow(table, __builtin_wasm_ref_null_extern(), 3);
  if (__builtin_wasm_table_size(table) != 3) return 5;
  v128_t twice = wasm_i32x4_add(wasm_i32x4_splat(x), wasm_i32x4_splat(x));
  v128_t swapped = wasm_i8x16_swizzle(twice, wasm_i8x16_const(3, 2, 1, 0, 7, 6, 5, 4, 11, 10, 9, 8, 15, 14, 13, 12));
  if (wasm_i32x4_extract_lane(swapped, 2) != 82 << 24) return 6;
  return 0;
}
