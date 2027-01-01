// The compiler does not read the members of these, as it has no `_Complex` and no
// array without a length. So it does not know their alignment.
struct packet { int n; int data[]; };
typedef struct packet wide_packet __attribute__((aligned(16)));
typedef struct packet packed_packet __attribute__((aligned(1)));
struct signal { int n; _Complex double z; };
typedef struct signal wide_signal __attribute__((aligned(32)));
typedef struct signal odd_signal __attribute__((aligned(2)));
union sample { int n; _Complex double z; };
typedef union sample packed_sample __attribute__((aligned(1)));
struct holder { char c; struct signal inner; };
typedef struct holder wide_holder __attribute__((aligned(64)));
