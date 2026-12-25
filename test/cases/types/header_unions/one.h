struct same { int a; };
union bits { int a : 3; int b; };
union packed { char c; int i; } __attribute__((packed));
union hidden { struct { int x; }; int y; };
union forward;
union number { int i; float f; };
struct shifted { char c; struct { int i; }; } __attribute__((packed, aligned(4)));
struct aligned { char c; struct { char i; } __attribute__((aligned(4))); };
struct inner_bits { struct { int a : 3; }; int b; };
