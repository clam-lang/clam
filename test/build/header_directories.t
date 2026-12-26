`cc` says where it looks for C headers, in English whatever the language is:

  $ cat > main.clm <<END
  > module c = #include "<stdlib.h>";
  > int main() { return c::abs(0); }
  > END
  $ mkdir translated && cat > translated/cc <<END
  > #!/bin/sh
  > test "\$LC_ALL" = C || exec echo 'la recherche commence ici :' >&2
  > exec $(command -v cc) "\$@"
  > END
  $ chmod +x translated/cc
  $ env LC_ALL=fr_FR.UTF-8 PATH=$PWD/translated:$PATH clamc -fsyntax-only main.clm

If it fails, or does not say it, that is the error:

  $ mkdir broken && cat > broken/cc <<END
  > #!/bin/sh
  > echo 'cc: no developer tools were found' >&2
  > exit 1
  > END
  $ chmod +x broken/cc
  $ PATH=$PWD/broken:$PATH clamc -fsyntax-only main.clm
  clamc: `cc -E -v` failed:
  cc: no developer tools were found
  [2]
  $ mkdir silent && cat > silent/cc <<END
  > #!/bin/sh
  > echo 'a compiler' >&2
  > END
  $ chmod +x silent/cc
  $ PATH=$PWD/silent:$PATH clamc -fsyntax-only main.clm
  clamc: `cc -E -v` does not say where it looks for headers
  [2]
