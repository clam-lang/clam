A new package. dune runs this in a directory that git takes for a broken
repository, and git does not look above the ceiling:

  $ export GIT_CEILING_DIRECTORIES=$PWD
  $ clam new hello
  created package `hello`
  $ cd hello && ls -A
  .git
  .gitignore
  clam.toml
  src
  $ cat clam.toml .gitignore src/main.clm
  [package]
  name = "hello"
  target/
  module stdio = #include "<stdio.h>";
  
  int main() {
      stdio::puts(c"hello, world");
      return 0;
  }
  $ clam run
  hello, world
  $ ls target/hello/hello
  target/hello/hello
  $ git status --short
  ?? .gitignore
  ?? clam.toml
  ?? src/
  $ cd ..

What `new` rejects, and leaves nothing of:

  $ clam new hello
  clam: `hello` already exists
      = help: use `clam init` to create a package in a directory that exists
  [2]
  $ clam new 2048
  clam: invalid package name `2048`
      = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
      = help: choose a name with `--name`
  [2]
  $ clam new "a b"
  clam: invalid package name `a b`
      = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
      = help: choose a name with `--name`
  [2]
  $ clam new other --name a/b
  clam: invalid package name `a/b`
      = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
      = help: choose a name with `--name`
  [2]
  $ test ! -e 2048 && test ! -e other
  $ clam new 2048 --name game && cat 2048/clam.toml
  created package `game`
  [package]
  name = "game"
  $ clam new
  Usage: clam new [--help] [--name=NAME] [OPTION]… PATH
  clam: required argument PATH is missing
  [124]

A path with directories that do not exist:

  $ clam new some/where/deep && ls -A some/where/deep
  created package `deep`
  .git
  .gitignore
  clam.toml
  src

`init` keeps what is there:

  $ mkdir -p old/src && cd old
  $ echo 'int main() { return 7; }' > src/main.clm
  $ printf '*.log' > .gitignore
  $ clam init
  created package `old`
  $ cat .gitignore clam.toml
  *.log
  target/
  [package]
  name = "old"
  $ clam run
  [7]
  $ clam init
  clam: `clam.toml` already exists
  [2]
  $ cd ..

It takes a directory, and does not ignore `target` twice:

  $ mkdir ignoring && echo /target > ignoring/.gitignore
  $ clam init ignoring --name chosen && cat ignoring/.gitignore ignoring/clam.toml
  created package `chosen`
  /target
  [package]
  name = "chosen"

In a git repository there is no new one:

  $ clam new hello/inner && ls -A hello/inner
  created package `inner`
  .gitignore
  clam.toml
  src

Without git there is none either:

  $ mkdir only && PATH=$PWD/only $(command -v clam) new plain && ls -A plain
  created package `plain`
  .gitignore
  clam.toml
  src

