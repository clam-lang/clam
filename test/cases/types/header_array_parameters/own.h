int by_array(int values[2]);
int read_only(const int values[]);
int by_grid(int count, int values[][count]);
int by_function(int f(_Complex double));
extern int unsized[];
int (*pointer_to_unsized(void))[];
