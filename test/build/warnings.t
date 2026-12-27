A warning is shown by each command, whether or not its module is compiled again:

  $ cat > main.clm <<EOF
  > module other = #include "other";
  > int main() { return other::pick(2); }
  > EOF
  $ cat > other.clm <<EOF
  > int pick(int n) {
  >     switch (n) { case 1: n++; case 2: return 0; default: return 1; }
  > }
  > EOF
  $ clam build main.clm
  warning: implicit fallthrough into a `switch` case
      ┌─ other.clm:2:31
    2 │      switch (n) { case 1: n++; case 2: return 0; default: return 1; }
      │                                ^^^^^^^ reached from the previous case
      = help: end the previous case with `break;`, or with `[[fallthrough]];` if this is intended
  $ clam build main.clm
  warning: implicit fallthrough into a `switch` case
      ┌─ other.clm:2:31
    2 │      switch (n) { case 1: n++; case 2: return 0; default: return 1; }
      │                                ^^^^^^^ reached from the previous case
      = help: end the previous case with `break;`, or with `[[fallthrough]];` if this is intended
  $ clam run main.clm 2>&1 | grep -c '^warning'
  1

What clang finds in the C is shown by `check` too, and by a build after it:

  $ cat > recursive.clm <<EOF
  > int f(int n) { return f(n); }
  > int main() { return 0; }
  > EOF
  $ clam check recursive.clm
  warning: function always calls itself
      ┌─ recursive.clm:1:5
    1 │  int f(int n) { return f(n); }
      │      ^ never returns
  $ clam build recursive.clm
  warning: function always calls itself
      ┌─ recursive.clm:1:5
    1 │  int f(int n) { return f(n); }
      │      ^ never returns

With an error in the same module it is shown once, and with one in another too:

  $ echo 'int bad() { return x; }' >> other.clm
  $ clam build -j1 main.clm 2>&1 | grep -E '^(warning|error)'
  warning: implicit fallthrough into a `switch` case
  error: cannot find `x` in this scope
  $ clam build -j1 main.clm 2>&1 | grep -E '^(warning|error)'
  warning: implicit fallthrough into a `switch` case
  error: cannot find `x` in this scope
  $ sed '$d' other.clm > new && mv new other.clm
  $ echo 'module other = #include "other"; int main() { return x; }' > main.clm
  $ clam build -j1 main.clm 2>&1 | grep -E '^(warning|error)'
  error: cannot find `x` in this scope
  warning: implicit fallthrough into a `switch` case

It is gone when the code is right, or the module is not in the program:

  $ sed 's/n++;/return n;/' other.clm > new && cp other.clm old && mv new other.clm
  $ echo 'module other = #include "other"; int main() { return 0; }' > main.clm
  $ clam build main.clm
  $ mv old other.clm && touch other.clm
  $ clam build main.clm 2>&1 | grep -c '^warning'
  1
  $ echo 'int main() { return 0; }' > main.clm
  $ clam build main.clm

The compiler alone prints it, or writes it where it is told to:

  $ clamc other.clm -o other.c 2>&1 | grep -c '^warning'
  1
  $ clamc other.clm -o other.c --warnings text && grep -c '^warning' text
  1
  $ echo 'int bad() { return x; }' >> other.clm
  $ clamc other.clm -o other.c --warnings text 2>&1 | grep -E '^(warning|error)'
  warning: implicit fallthrough into a `switch` case
  error: cannot find `x` in this scope
  $ test ! -e text
