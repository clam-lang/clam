enum color { RED, GREEN, BLUE };
enum level : unsigned char { LOW, HIGH = 200 };
enum offset { BACK = -2, FORWARD = 2 };
static inline enum color color_after(enum color color) { return color == BLUE ? RED : (enum color)(color + 1); }
static inline void turn_back(enum offset* offset) { *offset = BACK; }
typedef enum color (*step)(enum color);
static inline enum color twice(step step, enum color color) { return step(step(color)); }
