`CLAM_CC` is the C compiler to use, by its name or its path. This one writes down
what it is run for, and runs `clang`:

  $ mkdir bin
  $ cat > bin/other-clang <<EOF
  > #!/bin/sh
  > case "\$*" in
  >     *-E*) echo headers ;;
  >     *" -c "*) echo compile ;;
  >     *) echo link ;;
  > esac >> $PWD/log
  > exec $(command -v clang) "\$@"
  > EOF
  $ chmod +x bin/other-clang
  $ cat > main.clm <<EOF
  > module c = #include "<stdio.h>";
  > 
  > int main() {
  >     c::puts(c"hello");
  >     return 0;
  > }
  > EOF
  $ used() { sort log | uniq -c | sed 's/^ *//'; rm log; }

By a name on the `PATH`, all that `clang` does is done by it:

  $ PATH=$PWD/bin:$PATH CLAM_CC=other-clang clam run main.clm
  hello
  $ used
  2 compile
  1 headers
  1 link

By a path, which can have a space in it. A relative one is from the directory where
`clam` is started, and a package is built in its own:

  $ mkdir 'my tools' && mv bin/other-clang 'my tools/clang'
  $ CLAM_CC="$PWD/my tools/clang" clam run main.clm
  hello
  $ used
  2 compile
  1 headers
  1 link
  $ clam new hello 2> /dev/null && cd hello/src
  $ CLAM_CC='../../my tools/clang' clam run
  hello, world
  $ cd ../.. && used
  2 compile
  1 headers
  1 link
  $ CLAM_CC='my tools/clang' clamc -fsyntax-only main.clm
  $ used
  1 headers

With another one, everything is built again, and with the same one nothing is:

  $ CLAM_CC="$PWD/my tools/clang" clam build -v main.clm
  ninja: no work to do.
  $ clam build -j1 -v main.clm
  [1/4] clamc main.clm
  [2/4] clang target/main/main-3c4f3b90.c
  [3/4] clang target/main/runtime.c
  [4/4] link target/main/main
  $ CLAM_CC= clam build -v main.clm
  ninja: no work to do.
  $ CLAM_CC='my tools/clang' clam build -j1 -v main.clm
  [1/4] clamc main.clm
  [2/4] clang target/main/main-3c4f3b90.c
  [3/4] clang target/main/runtime.c
  [4/4] link target/main/main
  $ used
  2 compile
  1 headers
  1 link

One that is not there is an error. There are no options in it:

  $ CLAM_CC=clang-of-nobody clam build main.clm
  clam: `clang-of-nobody`, which `CLAM_CC` asks for, is not on the PATH
  [2]
  $ CLAM_CC='clang -O2' clam build main.clm
  clam: `clang -O2`, which `CLAM_CC` asks for, is not on the PATH
  [2]
  $ CLAM_CC=./nobody/clang clam check main.clm 2>&1 | sed "s#$PWD#DIR#"
  clam: `DIR/nobody/clang`, which `CLAM_CC` asks for, is not a program
  $ CLAM_CC=clang-of-nobody clamc -fsyntax-only main.clm
  clamc: `clang-of-nobody`, which `CLAM_CC` asks for, is not on the PATH, and it says where the headers of C are
  [2]
