typedef volatile int shared[2];
int by_array(int values[2]);
int read_only(const int values[]);
int by_volatile(volatile int values[]);
int by_volatile_typedef(shared values);
int by_grid(int count, int values[][count]);
int by_function(int f(long double));
extern int unsized[];
int (*pointer_to_unsized(void))[];
