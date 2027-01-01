#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/intext.h>
#include <caml/mlvalues.h>

/* There is nothing in the block. */
static void serialize(value block, uintnat* size_32, uintnat* size_64) {
    (void)block;
    *size_32 = 0;
    *size_64 = 0;
}

static uintnat deserialize(void* block) {
    (void)block;
    return 0;
}

/* Without a function that compares, `compare` raises. */
static struct custom_operations operations = {
    .identifier = "clam.incomparable",
    .finalize = custom_finalize_default,
    .compare = custom_compare_default,
    .hash = custom_hash_default,
    .serialize = serialize,
    .deserialize = deserialize,
    .compare_ext = custom_compare_ext_default,
    .fixed_length = custom_fixed_length_default,
};

/* `Marshal` finds the operations of a block that it reads by their name. */
value clam_incomparable_register(value unit) {
    (void)unit;
    caml_register_custom_operations(&operations);
    return Val_unit;
}

value clam_incomparable_make(value unit) {
    (void)unit;
    return caml_alloc_custom(&operations, 0, 0, 1);
}
