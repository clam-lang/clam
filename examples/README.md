Each example is a package of the workspace in the root's `clam.toml`. From anywhere in the repository:

```sh
clam build
clam run -p hello
clam run -p life
clam run -p calc -- '2 * (3 + 4) - 10 / 5'
clam run -p wordfreq < AGENTS.md
```

`clam build` builds all of them when it is not run inside one. The executables are in `target/NAME/NAME` in the root.

To add one, write `examples/NAME/src/main.clm` and list `examples/NAME` in the root's `clam.toml`.

`wordcount` does not compile yet, as it needs functors, so it is not in the workspace.
