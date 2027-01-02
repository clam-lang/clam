With `CLAM_TRACE`, each process writes where its time went to a file of its own
in that directory, which is made if it is not there:

  $ cat > main.clm <<EOF
  > int main() { return 0; }
  > EOF
  $ CLAM_TRACE=spans/new clam build main.clm
  $ ls spans/new | sed 's/-[0-9]*//' | sort | uniq -c | sed 's/^ *//'
  1 clam.json
  3 clamc.json
  $ cat spans/new/clam-*.json | grep -o '"name":"[^"]*"'
  "name":"parse"
  "name":"ninja"
  $ cat spans/new/clamc-*.json | grep -o '"name":"[^"]*"' | sort -u
  "name":"check functions"
  "name":"clang parse"
  "name":"lower"
  "name":"mono"
  "name":"parse"
  "name":"read implementation"
  "name":"warnings about the C"
  "name":"write C"

Each file is complete, also if there is an error:

  $ echo 'int main() { return x; }' > wrong.clm
  $ CLAM_TRACE=wrong clamc wrong.clm 2> errors
  [2]
  $ tail -c 2 wrong/clamc-*.json | tr -d '\n '
  }]

Nothing is written if it is empty:

  $ CLAM_TRACE= clamc -fsyntax-only main.clm
  $ ls
  errors
  main.clm
  spans
  target
  wrong
  wrong.clm
