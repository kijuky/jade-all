// 数えた回数と、移動を頼んだ相手を持って移動するエージェントです。
//
//   add            1 つ数えて、今の数を返します
//   go <行き先>    行き先の受け入れエージェントに移り、着いたら頼んだ相手に通知します
//   after <ミリ秒>  時間が過ぎたら、1 つ数えて、頼んだ相手に今の数を通知します。0 なら取り消します
//   where          自分の agent-identifier を返します
//   say <メッセージ>  渡された ACL メッセージを、そのまま送ります。拒否されたら、理由を返します
//   flood、chatter  拒否されるまで（多くても 20000 回）、送るかログに出力します。数は、最後の答えに変えます
//   quit           終わります
//   spin、eat、trap  制限を確かめるために、止まらない、メモリを使い切る、トラップする、のどれかをします
#include "jade_agent.h"

#define ROOM 65536
#define PEER 4096

// 移動で運ぶのは、これだけです
static struct {
  int count;
  unsigned length;
  char peer[PEER];
} kept;

static char input[ROOM];
static char output[ROOM];
static unsigned used;

typedef struct {
  const char *at;
  unsigned length;
} text;

static unsigned size(const char *word) {
  unsigned length = 0;
  while (word[length]) length++;
  return length;
}

static void put(const char *at, unsigned length) {
  for (unsigned i = 0; i < length && used < ROOM; i++) output[used++] = at[i];
}

static void word(const char *value) { put(value, size(value)); }

static void quoted(text value) {
  word("\"");
  for (unsigned i = 0; i < value.length; i++) {
    if (value.at[i] == '"') word("\\");
    put(value.at + i, 1);
  }
  word("\"");
}

static void number(int value) {
  char digits[12];
  unsigned at = sizeof digits;
  do {
    digits[--at] = '0' + value % 10;
    value /= 10;
  } while (value);
  put(digits + at, sizeof digits - at);
}

static int blank(char c) { return c == ' ' || c == '\n' || c == '\t' || c == '\r'; }

// 式を 1 つ読み飛ばした位置です
static unsigned after(text from, unsigned at) {
  if (from.at[at] == '"') {
    for (at++; at < from.length && from.at[at] != '"'; at++)
      if (from.at[at] == '\\') at++;
    return at + 1;
  }
  if (from.at[at] == '(') {
    at++;
    while (at < from.length && from.at[at] != ')') at = blank(from.at[at]) ? at + 1 : after(from, at);
    return at + 1;
  }
  while (at < from.length && !blank(from.at[at]) && from.at[at] != ')' && from.at[at] != '(') at++;
  return at;
}

static int same(text value, const char *expected) {
  unsigned length = size(expected);
  if (value.length != length) return 0;
  for (unsigned i = 0; i < length; i++) {
    char c = value.at[i];
    if (c >= 'A' && c <= 'Z') c += 'a' - 'A';
    if (c != expected[i]) return 0;
  }
  return 1;
}

// (request :sender ... :content ...) の、一番外の項目の値です。値が無ければ長さは 0 です
static text slot(text message, const char *name) {
  unsigned at = 1;
  int found = 0;
  while (at < message.length && message.at[at] != ')') {
    if (blank(message.at[at])) {
      at++;
      continue;
    }
    unsigned end = after(message, at);
    text item = {message.at + at, end - at};
    if (found) return item;
    found = same(item, name);
    at = end;
  }
  return (text){message.at, 0};
}

// 引用符を外して、その場で詰めます
static text plain(text value) {
  if (!value.length || value.at[0] != '"') return value;
  char *to = (char *)value.at + 1;
  unsigned length = 0;
  for (unsigned i = 1; i + 1 < value.length; i++) {
    if (value.at[i] == '\\' && value.at[i + 1] == '"') i++;
    to[length++] = value.at[i];
  }
  return (text){to, length};
}

static int inform(text to, text conversation, const char *head, text tail) {
  used = 0;
  word("(inform :receiver (set ");
  put(to.at, to.length);
  word(") :language counter :conversation-id ");
  quoted(plain(conversation));
  word(" :content ");
  // 数は、このエージェントの返事のどれにも付けます
  static char content[PEER];
  unsigned kept_used = used;
  word(head);
  word(" ");
  number(kept.count);
  if (tail.length) word(" ");
  put(tail.at, tail.length);
  unsigned length = used - kept_used;
  if (length > PEER) length = PEER;
  for (unsigned i = 0; i < length; i++) content[i] = output[kept_used + i];
  used = kept_used;
  quoted((text){content, length});
  word(")");
  return host_send(output, used);
}

static const text none = {"", 0};

EXPORT("alloc") char *alloc(unsigned length) { return length <= ROOM ? input : 0; }

EXPORT("start") void start(const char *data, unsigned length) {
  // 起動の引数は、数え始めの数です
  for (unsigned i = 0; i < length; i++) kept.count = kept.count * 10 + (data[i] - '0');
}

EXPORT("save") void save(void) {
  host_state((const char *)&kept, sizeof kept - PEER + kept.length);
}

EXPORT("resume") void resume(const char *data, unsigned length) {
  // 形が違う状態は、トラップして拒否します
  if (length < sizeof kept - PEER || length > sizeof kept) __builtin_trap();
  char *to = (char *)&kept;
  for (unsigned i = 0; i < length; i++) to[i] = data[i];
  if (kept.length != length - (sizeof kept - PEER)) __builtin_trap();
  inform((text){kept.peer, kept.length}, none, "arrived", none);
}

static const char *refusal(int answer) {
  return answer == FORBIDDEN ? "forbidden" : answer == TOO_MUCH ? "too-much" : "unreadable";
}

static int keep(text sender) {
  if (sender.length > PEER) return 0;
  kept.length = sender.length;
  for (unsigned i = 0; i < sender.length; i++) kept.peer[i] = sender.at[i];
  return 1;
}

static void go(text sender, text dock) {
  if (!keep(sender)) return;
  int refused = host_move(dock.at, dock.length);
  if (refused) inform(sender, none, refusal(refused), none);
}

static int starts(text value, const char *head) {
  unsigned length = size(head);
  return value.length > length && same((text){value.at, length}, head);
}

EXPORT("wake") void wake(void) {
  kept.count++;
  inform((text){kept.peer, kept.length}, none, "woke", none);
}

EXPORT("receive") void receive(const char *data, unsigned length) {
  text message = {data, length};
  text sender = slot(message, ":sender");
  text conversation = slot(message, ":conversation-id");
  text performative = {data + 1, after(message, 1) - 1};
  text protocol = plain(slot(message, ":protocol"));
  text content = plain(slot(message, ":content"));
  if (same(performative, "failure")) {
    // 移動できなかったことは、頼んだ相手に通知します
    if (same(protocol, "wasm-mobility-1"))
      inform((text){kept.peer, kept.length}, none, "stayed", content);
  } else if (same(content, "add")) {
    kept.count++;
    inform(sender, conversation, "count", none);
  } else if (starts(content, "go ")) {
    go(sender, (text){content.at + 3, content.length - 3});
  } else if (starts(content, "after ")) {
    unsigned delay = 0;
    for (unsigned i = 6; i < content.length; i++) delay = delay * 10 + (content.at[i] - '0');
    if (keep(sender)) host_wake_after(delay);
  } else if (starts(content, "say ")) {
    // 渡された ACL メッセージを、そのまま送ります
    int answer = host_send(content.at + 4, content.length - 4);
    if (answer) inform(sender, none, refusal(answer), none);
  } else if (same(content, "flood")) {
    int answer = ACCEPTED;
    for (int i = 0; i < 20000 && answer == ACCEPTED; i++) answer = inform(sender, none, "flood", none);
    kept.count = answer;
  } else if (same(content, "chatter")) {
    for (int i = 0; i < 20000; i++) host_log("chatter", 7);
  } else if (same(content, "where")) {
    static char own[PEER];
    unsigned known = host_self(own, sizeof own);
    if (known <= sizeof own) inform(sender, conversation, "here", (text){own, known});
  } else if (same(content, "quit")) {
    host_quit();
  } else if (same(content, "spin")) {
    for (;;) __asm__ volatile("");
  } else if (same(content, "eat")) {
    // 上限に着くと -1 が返ります。どこまで使えたかを返します
    while (__builtin_wasm_memory_grow(0, 1) != (unsigned long)-1) {}
    kept.count = __builtin_wasm_memory_size(0);
    inform(sender, conversation, "pages", none);
  } else if (same(content, "trap")) {
    // 途中で止まった呼び出しの分は、送られません
    inform(sender, conversation, "never", none);
    __builtin_trap();
  }
}
