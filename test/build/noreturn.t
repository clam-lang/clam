Clam trusts a header that says that a function does not return, also where it is
wrong. What follows the call is checked at run time:

  $ cat > leave.h <<EOF
  > _Noreturn void leave(int code);
  > void leave(int code) {}
  > EOF
  $ cat > main.clm <<EOF
  > module c = #include "leave.h";
  > 
  > module type Stops {
  >     [[noreturn]] void stop();
  > }
  > 
  > module quits {
  >     [[noreturn]] void stop() {
  >         c::leave(1);
  >     }
  > }
  > 
  > module first(elem : Stops) {
  >     int of(int*? p) {
  >         if (p == nullptr) {
  >             elem::stop();
  >         }
  >         return *p;
  >     }
  > }
  > 
  > module ints = first(quits);
  > 
  > int main() {
  >     return ints::of(nullptr);
  > }
  > EOF

clang does not compile a `noreturn` function that can return, so without the
keyword it takes this one:

  $ CFLAGS=-D_Noreturn= clam run main.clm
  main.clm:9:9: check failed: a `noreturn` function returned
  [134]
