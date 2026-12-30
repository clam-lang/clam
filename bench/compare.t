Three benchmarks of a base, in two runs. The least of each counts:

  $ cat > base1.json <<END
  > [ { "name": "check", "nanoseconds": 9e6, "allocated_words": 2e6 },
  >   { "name": "lower", "nanoseconds": 4e6, "allocated_words": 1e6 },
  >   { "name": "old", "nanoseconds": 4e6, "allocated_words": 1e6 } ]
  > END
  $ cat > base2.json <<END
  > [ { "name": "check", "nanoseconds": 5e6, "allocated_words": 2e6 },
  >   { "name": "lower", "nanoseconds": 7e6, "allocated_words": 1e6 } ]
  > END

One that takes longer is pointed out:

  $ cat > slower.json <<END
  > [ { "name": "check", "nanoseconds": 5e6, "allocated_words": 2.08e6 },
  >   { "name": "lower", "nanoseconds": 6e6, "allocated_words": 1e6 },
  >   { "name": "new", "nanoseconds": 4e6, "allocated_words": 1e6 } ]
  > END
  $ ./compare.exe --base base1.json,base2.json --head slower.json
  **No benchmark allocates over 5% more.**
  
  1 of 2 take over 20% longer. Times also differ between runs of the same compiler, so look at the allocations first.
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `lower` | 1.000 | 1.000 | +0.0% | 4.00 | 6.00 | +50% |
  
  New: `new`
  
  Removed: `old`
  
  <details><summary>All benchmarks</summary>
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `check` | 2.000 | 2.080 | +4.0% | 5.00 | 5.00 | +0% |
  | `lower` | 1.000 | 1.000 | +0.0% | 4.00 | 6.00 | +50% |
  
  </details>

So is one that allocates more. It may be that the benchmarks are others:

  $ cat > more.json <<END
  > [ { "name": "check", "nanoseconds": 5e6, "allocated_words": 2.2e6 },
  >   { "name": "lower", "nanoseconds": 4e6, "allocated_words": 1e6 } ]
  > END
  $ ./compare.exe --base base2.json --head more.json
  **1 of 2 benchmarks allocate over 5% more.**
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `check` | 2.000 | 2.200 | +10.0% | 5.00 | 5.00 | +0% |
  | `lower` | 1.000 | 1.000 | +0.0% | 7.00 | 4.00 | -43% |
  
  <details><summary>All benchmarks</summary>
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `check` | 2.000 | 2.200 | +10.0% | 5.00 | 5.00 | +0% |
  | `lower` | 1.000 | 1.000 | +0.0% | 7.00 | 4.00 | -43% |
  
  </details>
  $ ./compare.exe --benchmarks-changed --base base2.json --head more.json
  **1 of 2 benchmarks allocate over 5% more.**
  
  `bench/` has changed, so the two may not measure the same.
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `check` | 2.000 | 2.200 | +10.0% | 5.00 | 5.00 | +0% |
  | `lower` | 1.000 | 1.000 | +0.0% | 7.00 | 4.00 | -43% |
  
  <details><summary>All benchmarks</summary>
  
  | Benchmark | Mwords before | after | | ms before | after | |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `check` | 2.000 | 2.200 | +10.0% | 5.00 | 5.00 | +0% |
  | `lower` | 1.000 | 1.000 | +0.0% | 7.00 | 4.00 | -43% |
  
  </details>

The history has both as JSON:

  $ ./compare.exe --json --base base1.json,base2.json --head more.json
  {"benchmarks_changed":false,"base":[{"name":"check","nanoseconds":5000000.0,"allocated_words":2000000.0},{"name":"lower","nanoseconds":4000000.0,"allocated_words":1000000.0},{"name":"old","nanoseconds":4000000.0,"allocated_words":1000000.0}],"head":[{"name":"check","nanoseconds":5000000.0,"allocated_words":2200000.0},{"name":"lower","nanoseconds":4000000.0,"allocated_words":1000000.0}]}

A file with something else in it is an error, and so are two suites with nothing
in common:

  $ echo '{}' > wrong.json
  $ ./compare.exe --base base1.json --head wrong.json
  compare: wrong.json: Can't convert each element of non-array type object
  [123]
  $ echo '[]' > empty.json
  $ ./compare.exe --base base1.json --head empty.json
  compare: no benchmark is in both the base and the head
  [123]
