A package is built without naming a file:

  $ package() {
  >   mkdir -p $1/src && printf '[package]\nname = "%s"\n' $1 > $1/clam.toml
  >   cat > $1/src/main.clm <<EOF
  > module stdio = #include "<stdio.h>";
  > int main() { stdio::puts(c"hello, world"); return 0; }
  > EOF
  > }
  $ package hello && cd hello
  $ clam run
  hello, world
  $ clam check
  $ ls target/hello/hello
  target/hello/hello

From a directory in it, where the paths of options are from that directory:

  $ cd src && clam run
  hello, world
  $ clam build -o here && ./here
  hello, world
  $ mkdir include && echo '#define TEXT "from a header"' > include/text.h
  $ cat > main.clm <<EOF
  > module stdio = #include "<stdio.h>";
  > module text = #include "<text.h>";
  > int main() { stdio::puts(text::TEXT); return 0; }
  > EOF
  $ clam run -I include
  from a header
  $ clam build -I include --build-dir out && ls out/hello
  out/hello

The program runs in the directory that the command was given in:

  $ cat > main.clm <<EOF
  > module stdio = #include "<stdio.h>";
  > int main() { return stdio::fopen(c"main.clm", c"r") ? 0 : 1; }
  > EOF
  $ clam run

An error names the file from the package's directory:

  $ echo 'int main() { return x; }' > main.clm
  $ clam build
  error: cannot find `x` in this scope
      ┌─ src/main.clm:1:21
    1 │  int main() { return x; }
      │                      ^ not found in this scope
  [2]
  $ rm main.clm && clam build
  clam: src/main.clm: No such file or directory
  [2]
  $ cd ../..

A file can still be named, with or without a package:

  $ echo 'int main() { return 3; }' > hello/three.clm
  $ (cd hello && clam run three.clm)
  [3]
  $ mkdir none && cd none
  $ clam build
  clam: cannot find `clam.toml` in `$TESTCASE_ROOT/none` or any directory above it
      = help: name a file to build, or create a package with `clam init`
  [2]
  $ cd ..

Its name can be that of a command, or of the lock that a build takes:

  $ package check && (cd check && clam check && test ! -e target/check/check && clam run)
  hello, world
  $ package lock && (cd lock && clam run)
  hello, world

A manifest that is wrong:

  $ cd hello
  $ echo 'name = "hello"' > clam.toml && clam build
  clam: $TESTCASE_ROOT/hello/clam.toml: unknown key `name`
  [2]
  $ printf '[package]\nname = \n' > clam.toml && clam build
  clam: $TESTCASE_ROOT/hello/clam.toml: invalid syntax (no specific message for this error), at line 2, column 8
  [2]
  $ printf '[package]\nname = "a b"\n' > clam.toml && clam run
  clam: $TESTCASE_ROOT/hello/clam.toml: invalid `package.name`: `a b`
      = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
  [2]
