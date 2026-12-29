#include <stddef.h>
typedef unsigned long Size;
struct node { struct node* next; const char* name; union { int i; float f; }; unsigned bits : 3; };
struct handle;
extern int abs(int);
static Size length(const struct node* node) { return node ? 1 + length(node->next) : 0; }
int puts(const char* text);
int close_handle(struct handle* handle);
