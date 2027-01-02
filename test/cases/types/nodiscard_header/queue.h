struct [[nodiscard("it says \"no\"")]] status { int code; };
struct __attribute__((warn_unused_result)) old_status { int code; };
typedef struct [[nodiscard]] { int code; } named;
union [[nodiscard]] word { int bits; float value; };
enum [[nodiscard("an enum")]] kind { NONE, SOME };
typedef enum kind kind_t;

struct status push(int n);
struct old_status old_push(int n);
named named_push(int n);
union word word_push(int n);
enum kind kind_push(int n);
kind_t kind_t_push(int n);

[[nodiscard("use it")]] int pop(void);
__attribute__((warn_unused_result)) int old_pop(void);
[[gnu::warn_unused_result]] int gnu_pop(void);
int later(void);
[[nodiscard]] int later(void);
int before(void) __attribute__((warn_unused_result));
int before(void);

int plain(void);
struct status *pointer(void);
struct status (*callback(void))(int n);
[[deprecated("nodiscard")]] int text(void);
