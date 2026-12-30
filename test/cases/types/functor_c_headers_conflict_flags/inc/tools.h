#if defined(STRICT) && defined(UNIT)
#error "UNIT is already defined"
#endif
static inline int tool(void) { return 1; }
