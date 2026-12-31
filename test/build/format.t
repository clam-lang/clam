`clam-fmt` writes a file only if that changes it:

  $ printf 'int main(){return 0;}' > main.clm
  $ clam-fmt --check main.clm
  main.clm
  [1]
  $ clam-fmt main.clm
  $ cat main.clm
  int main() { return 0; }
  $ clam-fmt --check main.clm

With no file it reads its input:

  $ echo 'int  x ;' | clam-fmt
  int x;

A file with a syntax error stays as it is, and the others are formatted:

  $ echo 'int x = ;' > broken.clm
  $ echo 'int  y;' > other.clm
  $ clam-fmt broken.clm missing.clm other.clm
  error: expected an expression, found `;`
      ┌─ broken.clm:1:9
    1 │  int x = ;
      │          ^ expected an expression
  clam-fmt: missing.clm: No such file or directory
  [2]
  $ cat broken.clm other.clm
  int x = ;
  int y;

One that cannot be written is reported, and the others are formatted:

  $ echo 'int  x;' > locked.clm
  $ echo 'int  z;' > last.clm
  $ chmod 444 locked.clm
  $ clam-fmt locked.clm last.clm
  clam-fmt: locked.clm: Permission denied
  [2]
  $ cat locked.clm last.clm
  int  x;
  int z;

A file keeps its permissions, and a link stays a link:

  $ mkdir kept
  $ echo 'int  x;' > kept/script.clm
  $ chmod 755 kept/script.clm
  $ ln -s script.clm kept/link.clm
  $ clam-fmt kept/link.clm
  $ cat kept/script.clm
  int x;
  $ test -x kept/script.clm && test -L kept/link.clm

The new text is written beside the file first, and nothing else is left there:

  $ ls -A kept
  link.clm
  script.clm
  $ echo 'int  y;' > kept/script.clm
  $ chmod 555 kept
  $ clam-fmt kept/script.clm 2> /dev/null
  [2]
  $ cat kept/script.clm
  int  y;
  $ chmod 755 kept

An error always names the file:

  $ clam-fmt kept
  clam-fmt: kept: Is a directory
  [2]

A file can say that it is not to be formatted:

  $ printf '// clam-fmt: off\nint  x;\n' > off.clm
  $ clam-fmt off.clm
  $ clam-fmt --check off.clm
  $ clam-fmt < off.clm
  // clam-fmt: off
  int  x;

A file is formatted with the options of the `.editorconfig` files in its
directory and those above it:

  $ mkdir configured
  $ cat > configured/.editorconfig <<'END'
  > [*.clm]
  > indent_size = 2
  > max_line_length = 40
  > END
  $ printf 'void f(int n) { for (int i = 0; i < n; i++) { print(c"%%d of %%d\\n", i, n); } }' > configured/loop.clm
  $ cp configured/loop.clm default.clm
  $ clam-fmt configured/loop.clm default.clm
  $ cat configured/loop.clm
  void f(int n) {
    for (int i = 0; i < n; i++) {
      print(c"%d of %d\n", i, n);
    }
  }
  $ cat default.clm
  void f(int n) {
      for (int i = 0; i < n; i++) {
          print(c"%d of %d\n", i, n);
      }
  }

Standard input has no directory, so it has the default options:

  $ clam-fmt < configured/loop.clm
  void f(int n) {
      for (int i = 0; i < n; i++) {
          print(c"%d of %d\n", i, n);
      }
  }

An `.editorconfig` that cannot be read is an error, and the file stays as it is:

  $ echo 'int  x;' > configured/other.clm
  $ chmod 000 configured/.editorconfig
  $ clam-fmt configured/other.clm
  clam-fmt: configured/other.clm: $TESTCASE_ROOT/configured/.editorconfig: Permission denied
  [2]
  $ cat configured/other.clm
  int  x;
