// 使ってはいけない、末尾呼び出しを使います。
__attribute__((noinline)) static int other(int x) { return x + 1; }

__attribute__((export_name("f"))) int f(int x) { __attribute__((musttail)) return other(x); }
