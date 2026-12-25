typedef unsigned int u32;
enum plain { P_ZERO, P_ONE };
enum negative { N_BELOW = -1, N_ONE = 1 };
enum large { L_ONE = 1, L_LARGE = 3000000000 };
enum huge { H_ONE = 1, H_HUGE = 0x100000000 };
enum as_unsigned : unsigned int { U_ZERO, U_ONE };
enum as_int : int { I_ZERO, I_ONE };
enum as_typedef : u32 { T_ZERO, T_ONE };
enum as_byte : unsigned char { B_ZERO, B_ONE };
typedef enum { D_ZERO, D_ONE } typedefed;
struct holder {
    enum plain plain;
    enum as_unsigned as_unsigned;
    enum negative negative;
    enum plain bits : 2;
    enum plain all_bits : 32;
};
static inline enum plain to_plain(int n) { return (enum plain)n; }
static inline enum negative to_negative(int n) { return (enum negative)n; }
static inline typedefed to_typedefed(int n) { return (typedefed)n; }
#define CAST ((enum plain)0)
#define CAST_NEGATIVE ((enum negative)0)
#define NAMED P_ZERO
