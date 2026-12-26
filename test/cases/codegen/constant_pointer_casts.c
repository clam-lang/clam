#include "clam.h"
static const char* clam_file = "constant_pointer_casts.clm";

struct clam_constant_pointer_casts_A;
struct clam_constant_pointer_casts_B;
struct clam_array2_int;
struct clam_array1_int;
struct clam_constant_pointer_casts_A { char clam_0; char clam_1; int clam_2; };
struct clam_constant_pointer_casts_B { int clam_0; int clam_1; };
struct clam_array2_int { int clam_0[2]; };
struct clam_array1_int { int clam_0[1]; };
extern struct clam_constant_pointer_casts_A clam_constant_pointer_casts_a;
extern int* clam_constant_pointer_casts_plain;
extern void* clam_constant_pointer_casts_untyped;
extern struct clam_constant_pointer_casts_B* clam_constant_pointer_casts_cast;
extern int* clam_constant_pointer_casts_member;
extern struct clam_array2_int clam_constant_pointer_casts_numbers;
extern int* clam_constant_pointer_casts_element;
extern unsigned char* clam_constant_pointer_casts_text;
extern int clam_constant_pointer_casts_twice(int);
extern clam_function clam_constant_pointer_casts_function;
struct clam_constant_pointer_casts_A clam_constant_pointer_casts_a = {1, 2, 3};
int* clam_constant_pointer_casts_plain = (&clam_constant_pointer_casts_a.clam_2);
void* clam_constant_pointer_casts_untyped = ((void*)(&clam_constant_pointer_casts_a));
struct clam_constant_pointer_casts_B* clam_constant_pointer_casts_cast = ((struct clam_constant_pointer_casts_B*)(&clam_constant_pointer_casts_a));
int* clam_constant_pointer_casts_member = (&(*((struct clam_constant_pointer_casts_B*)(&clam_constant_pointer_casts_a))).clam_1);
struct clam_array2_int clam_constant_pointer_casts_numbers = {{1, 2}};
int* clam_constant_pointer_casts_element = (&(*((struct clam_array1_int*)(&clam_constant_pointer_casts_numbers.clam_0[1UL]))).clam_0[0UL]);
unsigned char* clam_constant_pointer_casts_text = ((unsigned char*)((char*)"a"));
clam_function clam_constant_pointer_casts_function = ((clam_function)((clam_function)clam_constant_pointer_casts_twice));

int clam_constant_pointer_casts_twice(int clam_0_x) {
    int clam_1_tmp = clam_mul_int(2, clam_0_x, 13, 29);
    return clam_1_tmp;
}

