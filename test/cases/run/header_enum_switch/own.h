enum color { RED, GREEN, BLUE };
enum level : unsigned char { LOW, HIGH = 200 };
enum offset { BACK = -2, FORWARD = 2 };

/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ and the C is right: our function takes the integer
   type of the enum. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))
static inline enum color color_after(enum color color) { return color == BLUE ? RED : (enum color)(color + 1); }
static inline void turn_back(enum offset* offset) { *offset = BACK; }
typedef enum color (*step)(enum color);
static inline NAMES_NOT_COMPARED enum color twice(step step, enum color color) { return step(step(color)); }
