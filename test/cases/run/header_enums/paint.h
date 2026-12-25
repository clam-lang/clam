enum color { RED, GREEN, BLUE };
typedef enum { SMALL, LARGE } size;
enum flags { READ = 1, WRITE = 2, ALL = READ | WRITE };
enum wide { FIRST, BIG = 0x80000000 };
enum below { UNDER = -1, OVER = 1 };
enum byte : unsigned char { LOW, HIGH = 255 };
enum huge { HUGE_ONE = 0x100000000, ONE = 1 };
struct shape { enum color color; size size; enum byte byte; enum { INNER = 9 } inner; };
typedef enum color (*picker)(enum flags);
