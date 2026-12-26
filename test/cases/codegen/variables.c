#include "clam.h"
static const char* clam_file = "variables.clm";

struct clam_array2_int;
struct clam_variables_P;
union clam_variables_U;
struct clam_variables_E;
struct clam_variables_B;
struct clam_slice_int;
struct clam_slice_slice_int;
struct clam_slice_char;
struct clam_array1_int;
struct clam_array2_slice_int;
struct clam_array2_int { int clam_0[2]; };
struct clam_variables_P { int clam_0; struct clam_array2_int clam_1; };
union clam_variables_U { int clam_0; float clam_1; };
struct clam_variables_E { int clam_tag; union { struct clam_variables_P clam_0; struct clam_void clam_1; }; };
struct clam_variables_B { unsigned int clam_0 : 3; unsigned int : 2; bool clam_2 : 1; };
struct clam_slice_int { int* clam_0; unsigned long clam_1; };
struct clam_slice_slice_int { struct clam_slice_int* clam_0; unsigned long clam_1; };
struct clam_slice_char { char* clam_0; unsigned long clam_1; };
struct clam_array1_int { int clam_0[1]; };
struct clam_array2_slice_int { struct clam_slice_int clam_0[2]; };
extern int clam_variables_f(int);
extern int clam_variables_sum;
extern struct clam_variables_P clam_variables_point;
extern struct clam_variables_P clam_variables_zeroes;
extern union clam_variables_U clam_variables_either;
extern struct clam_variables_E clam_variables_holds;
extern struct clam_variables_E clam_variables_empty;
extern struct clam_variables_B clam_variables_bits;
extern int* clam_variables_second;
extern void* clam_variables_untyped;
extern void* clam_variables_words;
extern int* clam_variables_nowhere;
extern clam_function clam_variables_function;
extern struct clam_slice_int clam_variables_slice;
extern struct clam_slice_int clam_variables_part;
extern struct clam_slice_int clam_variables_nothing;
extern struct clam_slice_slice_int clam_variables_nested;
extern struct clam_slice_char clam_variables_text;
static struct clam_array2_int clam_unnamed_0 = {{1, 2}};
static struct clam_array1_int clam_unnamed_1 = {{1}};
static struct clam_array2_int clam_unnamed_2 = {{2, 3}};
static struct clam_array2_slice_int clam_unnamed_3 = {{{(&clam_unnamed_1.clam_0[0UL]), 1UL}, {(&clam_unnamed_2.clam_0[0UL]), 2UL}}};
int clam_variables_sum = 7;
struct clam_variables_P clam_variables_point = {1, {{2, 3}}};
struct clam_variables_P clam_variables_zeroes = {};
union clam_variables_U clam_variables_either = {.clam_1 = (0x1.8p+0f)};
struct clam_variables_E clam_variables_holds = {.clam_tag = 0, .clam_0 = {1, {{2, 3}}}};
struct clam_variables_E clam_variables_empty = {.clam_tag = 1, .clam_1 = {}};
struct clam_variables_B clam_variables_bits = {5U, true};
int* clam_variables_second = (&clam_variables_point.clam_1.clam_0[1UL]);
void* clam_variables_untyped = ((void*)(&clam_variables_point));
void* clam_variables_words = ((void*)((char*)"hi"));
int* clam_variables_nowhere = ((void*)0);
clam_function clam_variables_function = ((clam_function)clam_variables_f);
struct clam_slice_int clam_variables_slice = {(&clam_unnamed_0.clam_0[0UL]), 2UL};
struct clam_slice_int clam_variables_part = {(&clam_variables_point.clam_1.clam_0[1UL]), 1UL};
struct clam_slice_int clam_variables_nothing = {((int*)alignof(int)), 0UL};
struct clam_slice_slice_int clam_variables_nested = {(&clam_unnamed_3.clam_0[0UL]), 2UL};
struct clam_slice_char clam_variables_text = {((char*)"hi"), 2UL};

int clam_variables_f(int clam_4_a) {
    return clam_4_a;
}

