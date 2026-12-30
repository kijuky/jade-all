// 移動プロトコル (https://github.com/kijuky/jade/wiki/WASM-エージェントの移動プロトコル) の「モジュールとホスト」を、C から使うための宣言です。
#pragma once

#define HOST(name) __attribute__((import_module("jade_agent_1"), import_name(name)))
#define EXPORT(name) __attribute__((export_name(name)))

// send と move の答えです
enum { ACCEPTED = 0, UNREADABLE = 1, FORBIDDEN = 2, TOO_MUCH = 3 };

HOST("send") int host_send(const char *text, unsigned length);
HOST("self") unsigned host_self(char *to, unsigned capacity);
HOST("now") long long host_now(void);
HOST("move") int host_move(const char *dock, unsigned length);
// ミリ秒です。過ぎると wake が呼ばれます。0 なら取り消します
HOST("wake_after") void host_wake_after(unsigned delay);
HOST("quit") void host_quit(void);
HOST("state") void host_state(const char *data, unsigned length);
HOST("log") void host_log(const char *text, unsigned length);
