#define FUNCTION __func__
#define OLD_FUNCTION __FUNCTION__
#define PRETTY __PRETTY_FUNCTION__
#define IN_PARENTHESES (__func__)
#define FIRST_LETTER (__func__[0])
#define LENGTH sizeof(__func__)
#define LINE __LINE__
#define NEXT_LINE (__LINE__ + 1)
#define FILE_NAME __FILE__
#define COUNT __COUNTER__
#define LINE_AS_TEXT AS_TEXT(__LINE__)
#define AS_TEXT(x) AS_TEXT_OF(x)
#define AS_TEXT_OF(x) #x
#define THROUGH LINE
#define STATEMENTS ({ int n = 1; n; })
static int here(const char* name, int line) { return line; }
#define CALL here(__func__, 1)
#define CALL_LINE here("", __LINE__)
