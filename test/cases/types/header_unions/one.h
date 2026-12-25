struct same { int a; };
union bits { int a : 3; int b; };
union packed { char c; int i; } __attribute__((packed));
union hidden { struct { int x; }; int y; };
union forward;
union number { int i; float f; };
