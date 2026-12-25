enum plain { ZERO, ONE };
enum negative { BELOW = -1 };
enum as_byte : unsigned char { BYTE };
enum plain* place(void);
void take(enum plain* p);
void call(void (*f)(enum plain));
