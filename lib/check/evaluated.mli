(** The values that a call of a `constexpr` function takes and gives, in the two
    forms that they have: as a [Typed.constant] in the typed tree, and as a
    [Core_eval.value] in the evaluator. Both are converted by their type, as
    neither form has it:

    {v
    type Point = struct { int x; int : 4; int y; };

    Typed.constant              Core_eval.value
    Struct_value [ 1; 2 ]       Parts { 0: 1, 2: 2 }      y is member 2,
                                                          after the padding
    v} *)

val argument :
  Ty.structs ->
  Ty.t ->
  Typed.constant ->
  (Core_eval.value, Constant.call_failure) result
(** [argument structs ty value] is the constant [value] of type [ty], as an
    argument for the evaluator. [structs] has the members of every struct.

    The address of a variable of a module is not implemented, and gives
    [Variable_argument]. A slice that is not of a string literal is not
    implemented either, and gives [Slice_argument]. *)

val result :
  Ty.structs ->
  Ty.t ->
  Core_eval.value ->
  (Typed.constant, Constant.call_failure) result
(** [result structs ty value] is what the evaluator gave, as a constant of type
    [ty]. A pointer into a local of the evaluation is [Points_into_evaluation].
    It raises for a part that was never set, which [Check] has ruled out:

    {v
    constexpr int* local() {
        int n = 1;
        return &n;
    }

    int* p = local();     Points_into_evaluation
    v} *)
