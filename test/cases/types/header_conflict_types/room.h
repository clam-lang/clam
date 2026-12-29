#ifndef SIZE
#define SIZE 4
#endif
#ifndef WORD
#define WORD int
#endif
#ifndef TEXT
#define TEXT char
#endif
struct room { int cells[SIZE]; struct room* next; };
struct hall { struct room* rooms; };
typedef WORD Word;
int fill(struct room* room);
int visit(int (*each)(struct hall hall));
Word next(void);
TEXT* text(void);
extern struct room first;
int half(int n);
int count(int n);
#define FIRST (*(&first))
#ifndef OTHER
#define OTHER one
#endif
enum level { LOW, HIGH = SIZE };
int is_high(enum level level);
enum size { SMALL, LARGE = SIZE * 1000000000l };
enum size how_large(void);
struct flags { unsigned WORD bits : 3; };
int flags(struct flags* flags);
union either { int n; char bytes[2 * SIZE]; };
int either(union either* either);
#ifdef PACKING
#pragma pack(push, PACKING)
#endif
struct packed { char c; int n; };
#ifdef PACKING
#pragma pack(pop)
#endif
int packed(struct packed* packed);
struct one { int x; };
struct both { struct one* first; struct OTHER* second; };
int both(struct both* both);
#define TWO struct { int a; } first; struct { WORD a; } second
struct unnamed { TWO; };
int unnamed(struct unnamed* unnamed);
