#include <stdint.h>
struct __attribute__((packed)) header { uint8_t kind; uint32_t length; uint16_t port; char name[5]; };
#pragma pack(push, 2)
typedef struct { char c; int i; double d; } two;
typedef union { char c[3]; int i; } two_union;
#pragma pack(pop)
#pragma pack(push, 4)
typedef struct { void* address; unsigned a : 20; unsigned b : 20; char last; } four;
#pragma pack(pop)
struct outer { char c; struct header inner; int after; };
struct __attribute__((packed)) bits { unsigned char kind; unsigned a : 20; unsigned b : 20; unsigned long long wide : 60; };
struct __attribute__((packed)) array { char c; int values[3]; };
