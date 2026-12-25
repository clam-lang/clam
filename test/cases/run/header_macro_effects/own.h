static int ticks;
static int tick(void) { return ++ticks; }
static double measure(void) { ticks += 10; return 0.5; }
static const int limit = 7;
enum color { RED, GREEN };
#define COMMA (tick(), 3)
#define COMMA_FLOAT (tick(), 1.5)
#define COMMA_CHAR (tick(), 'x')
#define COMMA_ENUM (tick(), GREEN)
#define COMMA_TWICE (tick(), tick(), 4)
#define TIMES_ZERO (tick() * 0)
#define AND_ZERO (tick() & 0)
#define ASSIGNS (ticks = 100)
#define STEPS ticks++
#define ADDS (ticks += 5, 6)
#define MEASURED (measure() * 0 + 2.5)
#define NOT_CALLED (1 ? 5 : tick())
#define SHORT_CIRCUIT (0 && tick())
#define SIZE_OF sizeof(tick())
#define NUMBER 42
#define SUM (1 + 2 * 3)
#define FROM_CONST (limit + 1)
#define REAL (0.5 + 0.25)
#define ENUM GREEN
#define LETTER 'a'
#define LARGE 0xffffffffffffffff
