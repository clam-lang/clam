struct opaque;
typedef struct opaque Opaque;
Opaque* make(void);
Opaque* _Nonnull sure(void);
typedef struct { int a : 3; int b; } Bits;
void by_value(Bits b);
long double real(void);
typedef long double Real;
void callback(void (*f)(int));
enum e { E };
enum e color(void);
inline int inlined(void) { return 1; }
static int hidden(void) { return 1; }
int renamed(void) __asm("something_else");
extern volatile int spin;
extern const int constant;
extern struct __attribute__((packed)) { char c; int i; } packed;
#define ONE 1
#define FLOAT 1.5L
#define TEXT "text"
#define TWICE(x) ((x) * 2)
#define KEYWORD static
#define EMPTY
#define FAR 0x100000000
#define CALL (make())
typedef struct Shared { int a; } Shared;
