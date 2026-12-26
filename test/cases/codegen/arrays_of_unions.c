#include "clam.h"
static const char* clam_file = "arrays_of_unions.clm";

struct clam_arrays_of_unions_P;
union clam_arrays_of_unions_U;
struct clam_arrays_of_unions_E;
struct clam_array2_struct_arrays_of_unions_P;
struct clam_array2_union_arrays_of_unions_U;
struct clam_array2_enum_union_arrays_of_unions_E;
struct clam_arrays_of_unions_P { int clam_0; };
union clam_arrays_of_unions_U { int clam_0; float clam_1; };
struct clam_arrays_of_unions_E { int clam_tag; union { int clam_0; struct clam_void clam_1; }; };
struct clam_array2_struct_arrays_of_unions_P { struct clam_arrays_of_unions_P clam_0[2]; };
struct clam_array2_union_arrays_of_unions_U { union clam_arrays_of_unions_U clam_0[2]; };
struct clam_array2_enum_union_arrays_of_unions_E { struct clam_arrays_of_unions_E clam_0[2]; };
extern struct clam_array2_struct_arrays_of_unions_P clam_arrays_of_unions_structs(struct clam_arrays_of_unions_P);
extern struct clam_array2_union_arrays_of_unions_U clam_arrays_of_unions_unions(union clam_arrays_of_unions_U);
extern struct clam_array2_enum_union_arrays_of_unions_E clam_arrays_of_unions_enums(struct clam_arrays_of_unions_E);

struct clam_array2_struct_arrays_of_unions_P clam_arrays_of_unions_structs(struct clam_arrays_of_unions_P clam_0_p) {
    return (struct clam_array2_struct_arrays_of_unions_P){{clam_0_p, clam_0_p}};
}

struct clam_array2_union_arrays_of_unions_U clam_arrays_of_unions_unions(union clam_arrays_of_unions_U clam_1_u) {
    return (struct clam_array2_union_arrays_of_unions_U){{clam_1_u, clam_1_u}};
}

struct clam_array2_enum_union_arrays_of_unions_E clam_arrays_of_unions_enums(struct clam_arrays_of_unions_E clam_2_e) {
    return (struct clam_array2_enum_union_arrays_of_unions_E){{clam_2_e, clam_2_e}};
}

