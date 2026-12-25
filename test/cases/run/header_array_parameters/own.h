typedef int pair[2];
typedef int grid[2][3];
typedef int (*reduce)(int count, const int values[]);
typedef int (*reduce_sized)(int count, int values[count]);
typedef void (*change)(pair p);
typedef int (*read_only)(const pair p);
typedef int (*corner)(grid g);
typedef int (*apply)(int f(int), int x);

int declared_twice(int count, const int values[2]);
int declared_twice(int count, const int* values);
