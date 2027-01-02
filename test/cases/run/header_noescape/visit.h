/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ in the `noescape`. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))

typedef void visit(__attribute__((noescape)) int *at);
typedef void visit2(int n, __attribute__((noescape)) int *at);
struct hooks { visit *first; visit2 *second[2]; };
extern visit *hook;
static inline visit *same(visit *f) { return f; }
static inline NAMES_NOT_COMPARED void each(visit **fs, int *at) { fs[0](at); }
static inline NAMES_NOT_COMPARED void run(const struct hooks *h, int *at) { h->first(at); h->second[1](2, at); }
static inline NAMES_NOT_COMPARED void by_value(struct hooks h, int *at) { h.first(at); }
typedef void handler(visit *inner, int *at);
static inline NAMES_NOT_COMPARED void nest(handler *h, visit *v, int *at) { h(v, at); }
static inline void set(visit **to) { }
