struct __attribute__((packed)) packet { char a; int b; char c; };
#pragma pack(push, 2)
struct two { char a; int b : 20; int c : 20; };
#pragma pack(pop)
