# Mono

`Mono.run` turns Core into Core with no ascribed modules in it. Before it, `m` in `module m : S = a;` has types, functions and variables of its own. After it there are only those of `a`, so an ascription costs nothing when the program runs.

```
module s : { type Point = struct { int x; int y; }; int sum(Point* p); } = shape;

s::Point own;                shape::Point own;
int %1 = s::sum(&own);       int %1 = shape::sum(&own);
```

`Lower.realized` makes the table of what each thing stands for, from what `Interface` found when it matched the modules ([check.md](check.md)). `a` can be ascribed too, so a name is followed until it stands for nothing else.

- `Core_map` goes through the Core and rebuilds it, with other types, bodies and globals in it. `Mono` gives it a `mapper` that says what to put for each, and looks at no statement itself.
- What a name stands for can be C's, or from a header. `Lower` can't tell, so it uses every function and variable of an ascribed module as one of Clam's, and `Mono` puts in the C name and adds the header.
- Two ascribed modules can be made from one. Their structs become one struct, and their functions one import.
- `Core_check` runs before and after it.
