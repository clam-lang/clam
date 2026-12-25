#define ONLY_TEXT "__func__ __LINE__ __FILE__"
#define __LINES__ 80
#define LINES __LINES__
static int here(const char* name, int line) { return line; }
#define PLAIN_CALL here("", 1)
