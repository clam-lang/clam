#pragma once

typedef char *text_t;
typedef int visit_t(int *at);
enum { FIRST = 1, SECOND };
#define NEVER_NULL(...) __attribute__((__nonnull__(__VA_ARGS__)))

int a_after(const char *text) __attribute__((nonnull));
__attribute__((nonnull)) int a_before(const char *text, int *count);
int a_numbered(char *to, const char *from, int *count) __attribute__((nonnull(1, 2)));
int a_two_attributes(char *to, const char *from, int *count) __attribute__((nonnull(1))) __attribute__((nonnull(3)));
int a_one_list(char *to, const char *from, int *count) __attribute__((cold, nonnull(2), pure));
int a_underscores(char *to, const char *from) __attribute__((__nonnull__(2)));
int a_macro(char *to, const char *from) NEVER_NULL(1);
int a_constant(char *to, const char *from) __attribute__((nonnull(SECOND)));
[[gnu::nonnull]] int a_c23(char *to, const char *from);
[[gnu::nonnull(2)]] int a_c23_numbered(char *to, const char *from);
int a_on_parameter(int *a __attribute__((nonnull)), int *b);
int a_on_second(int *a, int *b __attribute__((nonnull)));
__attribute__((nonnull)) int a_both(int *a __attribute__((nonnull)), int *b);
int a_static(int values[static 1], int other[]);
int a_const_static(int values[const static 2], int n);
int a_nonnull_type(int *_Nonnull p, int *_Nullable q, int *r);
int a_mixed(int n, char *to, double x, text_t text) __attribute__((nonnull));
int a_function(visit_t *f, int (*g)(int *), int *at) __attribute__((nonnull));
int a_function_numbered(visit_t *f, int (*g)(int *), int *at) __attribute__((nonnull(2)));
int a_parameter_of_parameter(int (*f)(int *) __attribute__((nonnull(1))), int *at);
int a_variadic(const char *format, ...) __attribute__((nonnull(1)));
int a_void(void *to, const void *from) __attribute__((nonnull));
int a_second_level(char **to, char *const *from) __attribute__((nonnull));

int a_twice(char *to, const char *from) __attribute__((nonnull(1)));
int a_twice(char *to, const char *from) __attribute__((nonnull(2)));
int a_later(char *to, const char *from);
int a_later(char *to, const char *from) __attribute__((nonnull));
int a_earlier(char *to, const char *from) __attribute__((nonnull));
int a_earlier(char *to, const char *from);

// What looks like a mark in a text
int a_deprecated(char *to, const char *from) __attribute__((deprecated("was __attribute__((nonnull)) before")));
int a_warning(char *to) __attribute__((warning("nonnull(1)")));

static inline int a_inline(int *p, int *q) __attribute__((nonnull(1)));
static inline int a_inline(int *p, int *q) { return *p + (q ? *q : 0); }

// A mark in the body of a function says nothing of the function
static inline int a_body(int *p) {
    extern int a_hidden(int *) __attribute__((nonnull));
    static int kept[2] = { 1, 2 };
    const char *note = "__attribute__((nonnull)) [ static ";
    return (p ? *p : 0) + kept[0] + (int)note[0];
}
static inline char *a_body_result(char *p) {
    extern char *a_hidden_result(void) __attribute__((returns_nonnull));
    return p;
}

__attribute__((returns_nonnull)) const char *r_before(int id);
char *r_after(int id) __attribute__((returns_nonnull));
[[gnu::returns_nonnull]] char *r_c23(int id);
char *r_both(char *from) __attribute__((returns_nonnull, nonnull));
char *r_none(char *from) __attribute__((nonnull));
visit_t *r_function(int id) __attribute__((returns_nonnull));
char *r_twice(int id);
char *r_twice(int id) __attribute__((returns_nonnull));
int (*r_returns_function(int *p))(int *q) __attribute__((nonnull));
char *r_deprecated(int id) __attribute__((deprecated("returns_nonnull")));
