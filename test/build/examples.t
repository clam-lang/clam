The examples are the packages of a workspace. `wordcount` is not in it, as it
needs functors, which the compiler does not have yet.

  $ cp -RL ../../clam.toml ../../examples . && chmod -R u+w .
  $ clam build && ls target
  calc
  hello
  life
  wordfreq
  $ clam run -p hello
  hello, world
  $ clam run -p life
  .#......
  ..#.....
  ###.....
  ........
  ........
  ........
  ........
  ........
  
  ........
  ..#.....
  ...#....
  .###....
  ........
  ........
  ........
  ........
  $ echo 'The cat and the dog. The end, and THE cat' > text
  $ clam run -p wordfreq < text
  4 the
  2 and
  2 cat
  1 dog
  1 end
  $ clam run -p calc -- '2 * (3 + 4) - 10 / 5'
  12
  $ clam run -p calc -- '10 - 4 - 3'
  3
  $ clam run -p calc -- '(1 + 2'
  error: expected `)`
  [1]
  $ clam run -p calc -- '1 + (2 *)'
  error: expected a number
  [1]
  $ clam run -p calc -- '1 2'
  error: unexpected text after the expression
  [1]
  $ clam run -p calc -- ''
  error: unexpected end
  [1]
  $ clam build -p calc -o calculate && ./calculate
  usage: ./calculate EXPRESSION
  [2]
