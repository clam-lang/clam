The compiler takes one module.

  $ echo 'int f() { return 1; }' > f.clm
  $ clamc f.clm | grep 'return 1'
      return 1;
  $ clamc f.clm -o f.c --depfile f.d && cat f.d
  f.c: \
    f.clm
  $ mkdir two
  $ echo 'int one() { return 1; }' > two/one.clm
  $ echo 'int two() { return 2; }' > two/two.clm
  $ cat > two/main.clm <<EOF
  > module two = #include "two";
  > module one = #include "one";
  > int main() { return one::one() + two::two() - 3; }
  > EOF
  $ clamc two/main.clm -o two/main.c --depfile two/main.d && cat two/main.d
  two/main.c: \
    two/main.clm \
    two/two.clm \
    two/one.clm
  $ rm -r two
  $ ls
  f.c
  f.clm
  f.d
  $ clamc -g f.clm | grep '#line.*clm'
  #line 1 "f.clm"
  $ clamc --emit-core f.clm
  int f() {
    return 1;
  }
  $ clamc -fsyntax-only f.clm
  $ clamc -fsyntax-only -fverify-intermediate-code f.clm
  $ clamc
  clamc: there is no file to compile
  [2]
  $ clamc --runtime f.clm
  clamc: `--runtime` takes no file
  [2]
  $ clamc --runtime-header f.clm
  clamc: `--runtime-header` takes no file
  [2]

Each stage names a file as it was given:

  $ mkdir dir && echo 'int a = ;' > dir/wrong.clm
  $ clamc -fparse-only dir/wrong.clm
  error: expected an expression, found `;`
      ┌─ dir/wrong.clm:1:9
    1 │  int a = ;
      │          ^ expected an expression
  [2]
  $ clamc -fresolve-only dir/wrong.clm
  error: expected an expression, found `;`
      ┌─ dir/wrong.clm:1:9
    1 │  int a = ;
      │          ^ expected an expression
  [2]
  $ rm -r dir

The names in the C do not depend on where the project is:

  $ mkdir -p one/lib two && echo 'module m = #include "lib/m"; int g() { return m::f(); }' > one/g.clm
  $ cp f.clm one/lib/m.clm && cp -r one two/deep
  $ (cd one && clamc g.clm) > one.c && (cd two/deep && clamc g.clm) > two.c && cmp one.c two.c
  $ rm -r one two one.c two.c

A module can have the name of one that has no file, as that of the C headers:

  $ echo 'typedef struct point { int x; } point; int get(point *p);' > p.h
  $ cat > '<C>.clm' <<EOF
  > module c = #include "p.h";
  > type struct_point = struct { long a; };
  > int f(c::point* p, struct_point q) { return c::get(p) + (int)q.a; }
  > EOF
  $ clamc '<C>.clm' -o both.c && rm '<C>.clm' p.h both.c

What it writes compiles with `clam.h` beside it:

  $ mkdir by_hand && clamc f.clm -o by_hand/f.c
  $ clamc --runtime -o by_hand/runtime.c
  $ clamc --runtime-header -o by_hand/clam.h
  $ (cd by_hand && clang -std=c23 -c f.c runtime.c && ls)
  clam.h
  f.c
  f.o
  runtime.c
  runtime.o

What is already there keeps its time:

  $ touch -t 200001010000 f.c old && clamc f.clm -o f.c && test ! f.c -nt old

A module is compiled without the ones it includes, and has only its own errors
with `--own-errors`. If it has none, those that stopped it go to the file:

  $ echo 'module bad = #include "bad"; int g() { return 1; }' > g.clm
  $ echo 'type T = missing;' > bad.clm
  $ clamc g.clm
  error: cannot find `missing` in this scope
      ┌─ bad.clm:1:10
    1 │  type T = missing;
      │           ^^^^^^^ not found in this scope
  [2]
  $ clamc --own-errors g.errors g.clm
  [2]
  $ tr '\036\037' ';,' < g.errors
  $TESTCASE_ROOT/bad.clm,9,cannot find `missing` in this scope,error: cannot find `missing` in this scope
      ┌─ bad.clm:1:10
    1 │  type T = missing;
      │           ^^^^^^^ not found in this scope
  ;
  $ clamc --own-errors bad.errors bad.clm 2> /dev/null
  [2]
  $ tr '\036\037' ';,' < bad.errors
  $TESTCASE_ROOT/bad.clm,9,cannot find `missing` in this scope;

The builder:

  $ clam build missing.clm
  clam: missing.clm: No such file or directory
  [2]
  $ clam build f.clm
  error: `main` function not found
      = in f.clm
  [2]
  $ mkdir only && ln -s $(command -v clamc) only/clamc
  $ PATH=$PWD/only $(command -v clam) build f.clm
  clam: `clang` is not on the PATH
  [2]
  $ ln -s $(command -v clang) only/clang
  $ PATH=$PWD/only $(command -v clam) build f.clm
  clam: `ninja` is not on the PATH
  [2]
  $ echo 'int main() { return 5; }' > five.clm
  $ clam build five.clm -o five && ./five
  [5]
  $ clam run five.clm
  [5]

A step that fails and says nothing, which would be a mistake in `clamc`:

  $ mkdir silent && printf '#!/bin/sh\nexit 2\n' > silent/clamc && chmod +x silent/clamc
  $ PATH=$PWD/silent:$PATH $(command -v clam) build five.clm
  clam: the build failed and nothing says why, which is a bug in clam; run it again with `-v` to see the step
  [2]

An error in a module that is found only while another is compiled. `clam` prints
it once, also if several steps find it:

  $ mkdir other && ln -s $(command -v clamc) other/real && cat > other/clamc <<'EOF'
  > #!/bin/sh
  > errors=$(echo "$*" | sed -n 's/.*--own-errors \([^ ]*\).*/\1/p')
  > case "$*" in
  > --runtime*) exec "$(dirname "$0")/real" "$@" ;;
  > *$PRINTED*) echo 'error: wrong' >&2; printf '/shared.clm\0371\037wrong\036' > "$errors" ;;
  > *) printf '/shared.clm\0371\037wrong\037error: wrong, found from elsewhere\n\036' > "$errors" ;;
  > esac
  > exit 2
  > EOF
  $ chmod +x other/clamc
  $ echo 'int shared() { return 1; }' > shared.clm
  $ cat > two_users.clm <<EOF
  > module shared = #include "shared";
  > int main() { return shared::shared(); }
  > EOF
  $ PRINTED=none PATH=$PWD/other:$PATH $(command -v clam) build two_users.clm
  error: wrong, found from elsewhere
  [2]
  $ PRINTED='shared.clm ' PATH=$PWD/other:$PATH $(command -v clam) build two_users.clm
  error: wrong
  [2]

What follows `--` is given to the program:

  $ cat > echo.clm <<EOF
  > module stdio = #include "<stdio.h>";
  > int main(char*[] args) {
  >     for (size_t i = 1; i < args.len; i++) stdio::puts(args[i]);
  >     return 0;
  > }
  > EOF
  $ clam run echo.clm -- 'one word' -v --help -- last
  one word
  -v
  --help
  --
  last
  $ clam run echo.clm --
  $ clam run echo.clm one
  Usage: clam run [--help] [OPTION]… [FILE]
  clam: too many arguments, don't know what to do with 'one'
  [124]
  $ clam build echo.clm -- one
  Usage: clam build [--help] [OPTION]… [FILE]
  clam: only `clam run` takes arguments after `--`
  [124]
  $ clam new made -- one
  Usage: clam new [--help] [--name=NAME] [OPTION]… PATH
  clam: only `clam run` takes arguments after `--`
  [124]
  $ test ! -e made

With `-v` each line of ninja's is printed as it comes. This ninja waits for its
first line to be read:

  $ mkdir slow && cat > slow/ninja <<END
  > #!/bin/sh
  > echo first
  > for i in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
  >   test -e seen && echo second && exit
  >   sleep 0.5
  > done
  > echo 'the first line was not printed'
  > END
  $ chmod +x slow/ninja
  $ PATH=$PWD/slow:$PATH clam build -v five.clm 2>&1 |
  > while read -r line; do echo "$line"; touch seen; done
  first
  second

A file that `clamc` can't write is an error, also the second one of a module that
applies a functor:

  $ echo 'int f() { return 1; }' > one.clm
  $ clamc one.clm -o missing/one.c
  clamc: missing/one.c: No such file or directory
  [2]
  $ clamc --runtime -o missing/runtime.c
  clamc: missing/runtime.c: No such file or directory
  [2]
  $ cat > applies.clm <<END
  > module one = #include "one";
  > module type One {
  >     int f();
  > }
  > module twice(it : One) {
  >     int g() { return 2 * it::f(); }
  > }
  > module a = twice(one);
  > END
  $ mkdir applies.functors.c
  $ clamc applies.clm -o applies.c
  clamc: applies.functors.c: Is a directory
  [2]

The limits of an evaluation at compile time reach `clamc` through `clam`:

  $ cat > deep.clm <<EOF
  > constexpr int depth(int n) { return n == 0 ? 0 : 1 + depth(n - 1); }
  > int three = depth(3);
  > EOF
  $ clamc -fsyntax-only deep.clm
  $ clam check -fconstexpr-depth=3 deep.clm 2>&1 | grep nests
      │              ^^^^^^^^ it nests more than 3 calls
  $ clam check -fconstexpr-steps=3 deep.clm 2>&1 | grep steps
      │              ^^^^^^^^ it takes more than 3 steps
      = help: raise the limit with `-fconstexpr-steps=N`
  $ rm -r deep.clm target

A feature with a number needs one that is not negative, and one without takes
none:

  $ clamc -fconstexpr-depth f.clm
  Usage: clamc [--help] [OPTION]… [FILE]
  clamc: option '-f': `-fconstexpr-depth` needs `=N`
  [124]
  $ clamc -fconstexpr-steps=-1 f.clm
  Usage: clamc [--help] [OPTION]… [FILE]
  clamc: option '-f': `-fconstexpr-steps` needs a number that is not negative
  [124]
  $ clam check -fconstexpr-depth=many f.clm
  Usage: clam check [--help] [OPTION]… [FILE]
  clam: option '-f': `-fconstexpr-depth` needs a number that is not negative
  [124]
  $ clamc -fsyntax-only=3 f.clm
  Usage: clamc [--help] [OPTION]… [FILE]
  clamc: option '-f': `-fsyntax-only` takes no value
  [124]
