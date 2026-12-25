static int ticks;
static int tick(void) { return ++ticks; }
#define TICK (tick(), 3)
#define THREE 3
