What is nested so deeply that clang does not read the C is an error. In a chain of
`? :`, each one is in the `else` of the C of the one before:

  $ chain() { for i in $(seq 2500); do echo "        n == $i ? $i :"; done; }
  $ cat > deep.clm <<EOF
  > int same(int n) {
  >     return
  > $(chain)
  >         0;
  > }
  > 
  > int main() {
  >     return same(0);
  > }
  > EOF
  $ clam check deep.clm
  error: code is nested too deeply
       ┌─ deep.clm:2050:9
  2049 │            n == 2047 ? 2047 :
  2050 │ ╭          n == 2048 ? 2048 :
  2051 │ │          n == 2049 ? 2049 :
       · │  
  2502 │ │          n == 2500 ? 2500 :
  2503 │ │          0;
       │ ╰──────────^ 
  2504 │    }
       = note: clang says: bracket nesting level exceeded maximum of 2048
       = help: move a part of it into a function of its own
  [2]
  $ clamc deep.clm -o deep.c
  error: code is nested too deeply
       ┌─ deep.clm:2050:9
  2049 │            n == 2047 ? 2047 :
  2050 │ ╭          n == 2048 ? 2048 :
  2051 │ │          n == 2049 ? 2049 :
       · │  
  2502 │ │          n == 2500 ? 2500 :
  2503 │ │          0;
       │ ╰──────────^ 
  2504 │    }
       = note: clang says: bracket nesting level exceeded maximum of 2048
       = help: move a part of it into a function of its own
  [2]
  $ clam build deep.clm 2>&1 | grep error
  error: code is nested too deeply

Checking alone makes no C:

  $ clamc -fsyntax-only deep.clm

A chain of `else if` is flat in the C:

  $ cat > flat.clm <<EOF
  > int same(int n) {
  >     $(for i in $(seq 2500); do echo "if (n == $i) { return $i; } else"; done)
  >     { return 0; }
  > }
  > 
  > int main() {
  >     return same(2500) - 2500;
  > }
  > EOF
  $ clam run flat.clm

The C for a functor is only made where it is applied, and the error is in the file
of the functor:

  $ cat > lib.clm <<EOF
  > module type Any {
  >     type Key;
  > }
  > 
  > module deep(elem : Any) {
  >     int same(int n) {
  >         return
  > $(chain)
  >             0;
  >     }
  > }
  > EOF
  $ cat > main.clm <<EOF
  > module lib = #include "lib";
  > 
  > module ints {
  >     type Key = int;
  > }
  > 
  > module deep = lib::deep(ints);
  > 
  > int main() {
  >     return deep::same(0);
  > }
  > EOF
  $ clam check main.clm 2>&1 | head -4
  error: code is nested too deeply
       ┌─ lib.clm:2055:9
  2054 │            n == 2047 ? 2047 :
  2055 │ ╭          n == 2048 ? 2048 :
  $ clamc main.clm -o main.c > /dev/null 2>&1
  [2]
  $ clam build main.clm 2>&1 | grep error
  error: code is nested too deeply
