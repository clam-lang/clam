#include <stdint.h>
typedef int wide __attribute__((aligned(16)));
typedef unsigned short u16_any __attribute__((aligned(1)));
typedef double dbl4 __attribute__((aligned(4)));
typedef struct { wide w; char c; } holder;
#pragma pack(push, 1)
struct packet { char kind; u16_any port; dbl4 value; u16_any list[3]; struct { char pad; u16_any in; } nest; };
#pragma pack(pop)
typedef struct packet packet_any __attribute__((aligned(1)));
typedef int (*callback)(wide *at, const u16_any *port);
static inline int call(callback f, wide *at, const u16_any *port) { return f(at, port); }
#define PORT_OF(p) ((p)->port)
static inline u16_any *port_of(struct packet *p) { return &p->port; }
typedef volatile u16_any reg_t;
typedef wide *wide_ptr;
typedef wide_ptr __attribute__((aligned(16))) wide_ptr16;
typedef enum { A, B } kind_t;
typedef kind_t kind_any __attribute__((aligned(1)));
typedef _Bool flag_any __attribute__((aligned(1)));
struct kinds { char c; kind_any k; } __attribute__((packed));
typedef union { u16_any port; char b[2]; } __attribute__((packed)) un;
typedef unsigned char raw[6];
typedef raw raw8 __attribute__((aligned(8)));
