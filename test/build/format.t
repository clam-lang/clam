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
