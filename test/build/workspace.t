A workspace has packages, and builds them all in its own `target`:

  $ member() {
  >   mkdir -p $1/src && printf '[package]\nname = "%s"\n' $2 > $1/clam.toml
  >   cat > $1/src/main.clm <<EOF
  > module stdio = #include "<stdio.h>";
  > int main(char*[] args) {
  >     stdio::printf(c"$2 with %zu\n", args.len - 1);
  >     return 0;
  > }
  > EOF
  > }
  $ workspace() { printf '[workspace]\nmembers = [%s]\n' "$1" > clam.toml; }
  $ mkdir all && cd all
  $ member one one && member some/two two
  $ workspace '"one", "some/two"'
  $ clam check && test ! -e target/one/one
  $ clam build && ls -d target/*/* one/* some/two/* | grep -v '\.'
  one/src
  some/two/src
  target/one/one
  target/two/two
  $ clam run -p two -- a b
  two with 2

In a package it is that one, and another can still be named:

  $ cd some/two/src
  $ clam run
  two with 0
  $ clam run -p one
  one with 0
  $ clam build -o here && ./here
  two with 0
  $ cd ../../.. && test ! -e some/two/target
  $ rm -r target && (cd one && clam build) && ls target
  one

A directory of the workspace that is in no package is as the root:

  $ (cd some && clam run)
  clam: cannot tell which package to run
      = note: the workspace has `one` and `two`
      = help: choose one with `-p`
  [2]
  $ clam run
  clam: cannot tell which package to run
      = note: the workspace has `one` and `two`
      = help: choose one with `-p`
  [2]
  $ clam build -o out
  clam: `-o` can only be used with one package
      = note: the workspace has `one` and `two`
      = help: choose one with `-p`
  [2]
  $ clam build --build-dir out
  clam: `--build-dir` can only be used with one package
      = note: the workspace has `one` and `two`
      = help: choose one with `-p`
  [2]
  $ clam build -p one -o out && ./out
  one with 0
  $ clam run -p three
  clam: cannot find a package named `three`
      = note: found `one` and `two`
  [2]
  $ clam run -p 3
  Usage: clam run [--help] [OPTION]… [FILE]
  clam: option '-p': invalid package name `3`: a name starts with a letter, and
        has only letters, digits, `-`, and `_`
  [124]
  $ clam run -p one one/src/main.clm
  Usage: clam run [--help] [OPTION]… [FILE]
  clam: `-p` cannot be used with a FILE
  [124]

With one member there is nothing to choose:

  $ workspace '"one"' && clam run
  one with 0

A package that is not listed is on its own:

  $ (cd some/two && clam run && ls -d target)
  two with 0
  target
  $ rm -r some/two/target

An error names the file from the workspace, and the other packages are built:

  $ workspace '"one", "some/two"' && rm -rf target
  $ echo 'int main() { return x; }' > one/src/main.clm
  $ clam build
  error: cannot find `x` in this scope
      ┌─ one/src/main.clm:1:21
    1 │  int main() { return x; }
      │                      ^ not found in this scope
  [2]
  $ ls target/two/two
  target/two/two
  $ rm one/src/main.clm && clam build
  clam: one/src/main.clm: No such file or directory
  [2]
  $ member one one

A package is found through another one that it is in:

  $ member one/inner inner && workspace '"one", "one/inner"'
  $ (cd one/inner && clam run) && ls target
  inner with 0
  inner
  one
  two

A member needs no manifest, and has the name of its directory:

  $ bare() { member $1 ${1##*/} && rm $1/clam.toml; }
  $ bare plain && bare one/deep && workspace '"plain", "one", "one/deep"'
  $ rm -rf target && clam build && ls target
  deep
  one
  plain
  $ clam run -p plain
  plain with 0
  $ (cd plain/src && clam run)
  plain with 0
  $ (cd one/deep/src && clam run)
  deep with 0
  $ (cd one/src && clam run)
  one with 0
  $ test ! -e plain/target
  $ bare 2048 && workspace '"2048"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: the directory of the member `2048` is not a valid package name
      = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
      = help: name the package in `2048/clam.toml`
  [2]
  $ printf '[package]\nname = "game"\n' > 2048/clam.toml && clam run
  2048 with 0
  $ mkdir empty && workspace '"empty"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: cannot find `empty/src/main.clm` of the member `empty`
  [2]

A directory that is not listed and has no manifest is part of the package around it:

  $ workspace '"plain", "one"' && (cd one/deep && clam run)
  one with 0

Workspaces that are wrong:

  $ workspace '' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: the workspace has no members
  [2]
  $ workspace '"one", "missing"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: cannot find `missing/src/main.clm` of the member `missing`
  [2]
  $ (cd one && clam build)
  clam: $TESTCASE_ROOT/all/clam.toml: cannot find `missing/src/main.clm` of the member `missing`
  [2]
  $ workspace '"some/*"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: cannot find `some/*/src/main.clm` of the member `some/*`
  [2]
  $ workspace '"../all"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: invalid `workspace.members[0]`: `../all`
      = note: a member is a directory below that of the workspace
  [2]
  $ member again one && workspace '"one", "again"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: two members are named `one`
      = note: they are `one` and `again`
  [2]
  $ workspace '"one", "one"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: two members are named `one`
      = note: they are `one` and `one`
  [2]
  $ mkdir nested && printf '[workspace]\nmembers = ["a"]\n' > nested/clam.toml
  $ workspace '"nested"' && clam build
  clam: $TESTCASE_ROOT/all/clam.toml: the member `nested` is a workspace, not a package
  [2]
  $ printf '[package]\nname = "a"\n[workspace]\nmembers = ["one"]\n' > clam.toml
  $ clam build
  clam: $TESTCASE_ROOT/all/clam.toml: `package` and `workspace` cannot be in the same file
  [2]
