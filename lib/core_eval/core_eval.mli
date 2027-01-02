(** Runs a `constexpr` function at compile time, on its Core. `Check` asks for
    this where a constant is needed and the program calls a `constexpr`
    function:

    {v
    constexpr int triangle(int n) {
        int total = 0;
        for (int i = 1; i <= n; i++) total += i;
        return total;
    }

    int table = triangle(3);
    v}

    `Check` checks `triangle` and lowers it alone (`Lower.function_alone`), and
    gives this module its Core and the argument 3:

    {v
    int triangle(int n) {               n          3
      int total;                        total      unset
      total = 0;                        total      0
      {
        int i;
        i = 1;                          i          1
        l3: loop {                      once for each i: 1, 2, 3, 4
          bool %5 = i <= n;
          if (%5) {} else { break l3; }   with i = 4, out of the loop
          total = total + i;            total      1, 3, 6
          i = i + 1;
        }
      }                                 i is freed
      return total;                     the result: 6
    }
    v}

    The evaluator does what each statement says, in order, as the program would
    when it runs. It is not a second meaning of the language: `Lower` has
    already decided the order of evaluation, what a `defer` and a `switch` do,
    and which checks there are. A check that fails is an error here, as it would
    stop the program.

    An enum always has one of its values here: each comes from a constant or a
    checked conversion, and a cast of a pointer to another type stops the
    evaluation. So a `switch` on an enum that has a case for each value, and its
    `#fail "no case"`, raises if it is reached, as a mistake of the compiler.

    {1 Memory}

    Each local is a block of memory of its own: a parameter, a variable, or a
    temporary. A block holds one {!value}, which can have others in it. A
    pointer is a block and a path in it:

    {v
    int[4] values = {};               block 2: Parts {} with the rest Zero
    int* p = &values[1];              Pointer { block 2, [ Element 1 of 4 ] }
    values[1] = 7;                    block 2: Parts { 1: 7 } with the rest Zero
    return *p;                        7
    v}

    A block is freed at the end of the list of statements that declares it, and
    those of a function when it returns. A pointer to it that is used after that
    is an error. Nothing is allocated in any other way, and no variable of a
    module can be read: the body of a `constexpr` function cannot name one,
    which `Check` has made sure of. *)

module Parts : Map.S with type key = int

(** What a part of a value is before anything is put there. *)
type fill =
  | Zero  (** as in [int[4] values = {};] *)
  | Unset
      (** as in `int x;`. [Check] rejects a read of a variable that may not be
          set, so the evaluator raises if it reads one. *)

type block
(** A block of the memory of an evaluation. *)

(** A value of a type of Core. Its type is not in it: it is known from the place
    or the step that the value is of. *)
type value =
  | Integer of Integer.typed_value  (** also an enum, and a `size_t` *)
  | Floating of { ty : Floating.t; value : Floating.value }
  | Bool of bool
  | Null  (** a pointer or a pointer to a function *)
  | Function of Core.global  (** a pointer to this function: `&f` *)
  | Pointer of pointer
  | Alignment of Core.ty
      (** `alignof(T)`, a `size_t` that only the C compiler knows. It is the
          address that an empty slice has, and nothing more can be done with it.
      *)
  | Parts of { set : value Parts.t; rest : fill }
      (** a struct, a slice or an array, by the index of each member or element.
          One that is not in [set] is [Filled rest]. A slice has two members:
          the pointer, 0, and the length, 1. *)
  | Union of { member : int; value : value }
      (** a union that has this member set, by its index *)
  | Case of { case : int; payload : value }
      (** an enum union that holds this case, by its index *)
  | Filled of fill  (** a value with nothing but [fill] in it, of any type *)

and pointer = { target : target; path : step list; pointee : Core.ty }
(** Where a pointer points: what it points into, and the path from there, the
    outermost step first. [pointee] is the type of the object that it points to,
    so that a cast to a pointer of another type is found. *)

and target =
  | Local of block  (** a block of the evaluation *)
  | Text of { element : Integer.t; units : int iarray }
      (** a string literal, which lasts as long as the program. [units] does not
          have the zero at its end, which can be read too. *)
  | Nowhere
      (** the address of an empty slice: [Alignment] as a pointer, to no object
      *)

(** One step of a path into a value. *)
and step =
  | Field of int  (** a member of a struct or a slice, by its index *)
  | Alternative of int  (** a member of a union *)
  | Payload of int  (** the payload of the case of an enum union *)
  | Element of { index : int; length : int }
      (** an element of an array of that length. A pointer can have the length
          as its index, past the last element, as `xs[4..]` of an `int[4]` does.
      *)

type function_ = {
  fn : Core.fn;
  declared_const : Core.local list;
      (** the variables of [fn] that the program declares `const`, which are not
          `const` in Core *)
}
(** A function to run. [Lower.function_alone] makes one. *)

type bodies
(** The members of the structs, unions and enum unions of a program. All the
    functions of a file share one, so that each struct is converted to Core once
    for the file, and only if an evaluation goes into it. Comparing pointers
    needs which structs take no room, which is found once too.

    {v
    type Node = struct { int value; Node*? next; };
    type Far = struct { Node* node; };

    constexpr int first(Far* far) {
        Node n = { 1, nullptr };
        return *(&n.value);      goes into `n`, and so needs the members of `Node`
    }
    v}

    `first` names `Far`, but nothing goes into one, so nobody asks for it. *)

val bodies : (Symbol.Body_id.t -> Core.body) -> bodies
(** [bodies body_of] has what [body_of] gives for each id. It is asked once for
    each, when that is first needed, so what it gives has to be final. *)

(** Why an evaluation stops at a statement. *)
type problem =
  | Undefined of Arithmetic.undefined
      (** a check that fails, as `1 / 0`, or `xs[4]` of an `int[4]` *)
  | Freed  (** a pointer to a local whose block has ended *)
  | Reinterpreted
      (** a cast of a pointer to an integer or to a pointer to another type, as
          `(float* )(&i)`, or of an integer to a pointer *)
  | Called_as_another_type
      (** a call of a function through a pointer to a function of another type,
          as `((long(int)* )f)(1)` of `int f(int n)`, which is undefined in C
          (C23 6.3.3.3) *)
  | Inactive_member
      (** a read of a member of a union, or of a case of an enum union, that is
          not the one that it holds, or a write to a part of one, as `u.p.x = 1`
          where `u` holds `u.f`. A write of a whole member sets it. *)
  | Volatile  (** a read or a write of a `volatile` place *)
  | Writes_text  (** a write to a string literal, through a cast *)
  | Writes_const
      (** a write through a pointer to what is declared `const`, after a cast,
          as `*(int* )(&i) = 8` of a `const int i` *)
  | Not_constant
      (** what is known only when the program runs: an [Alignment] as a number,
          an order between pointers to different objects, `==` and `!=` of a
          pointer one past the end of an array and one to another object or
          part, which may start there, or any comparison of a pointer into a
          string literal or of the address of an empty slice, also `==` and `!=`
      *)
  | Compares_functions
      (** `f == g` or `f != g` of two pointers to functions, also to one
          function. Two names can be one function, as `viewed::get` is
          `counter::get` after `module viewed : Getter = counter;`, and only
          [Mono] finds that out. *)

type place = { function_ : Symbol.t; at : Source.Span.t }
(** A statement of the body of [function_], whose span is [at]. *)

(** Why an evaluation stops. ['stop] is what [find] gives for a function that
    cannot be run. *)
type 'stop failure =
  | Failed of { problem : problem; places : place list }
      (** at a statement of the function that was called, or of one that this
          calls. [places] has the statement that runs in each function then,
          that of the function that was called first. In the last one is the
          [problem], so [places] is never empty:

          {v
          constexpr int ratio(int n) { return divide(n, 0); }
          constexpr int divide(int a, int b) { return a / b; }

          ratio(1)    [ in ratio:  divide(n, 0)
                        in divide: a / b ]
          v} *)
  | Too_many_steps
  | Too_deep  (** more calls are nested than [depth] lets *)
  | Stack_full of { nested : int }
      (** the stack of the compiler is full, with [nested] calls, fewer than
          [depth] *)
  | Stopped of 'stop

val default_steps : int
(** [default_steps] is how many steps an evaluation can take if
    `-fconstexpr-steps=N` does not say: 1048576, as in clang. *)

val default_depth : int
(** [default_depth] is how many calls can be nested in an evaluation if
    `-fconstexpr-depth=N` does not say: 512, as in clang. *)

val call :
  floating:Arithmetic.floating_rule ->
  steps:int ->
  depth:int ->
  bodies:bodies ->
  find:(Core.global -> (function_, 'stop) result) ->
  function_ ->
  value list ->
  (value, 'stop failure) result
(** [call ~floating ~steps ~depth ~bodies ~find f args] is the result of calling
    [f] with [args], one for each parameter. [bodies] has the members of every
    struct that a value in it can have. A function that returns `void` gives
    [Filled Zero].

    [find] gives the functions that [f] calls. A call of one that it gives an
    [Error] for stops the evaluation with that. It is asked for every function
    that is called, by its name or through a pointer, and only it knows whether
    the function can run at compile time.

    Two pointers to objects compare by address, as in C++: `(void* )&s == (void*
    )&s.x` is true, as a struct starts with its first member, and pointers into
    two objects are not equal. A pointer one past the end of an array compared
    with one to another object or part stops the evaluation with [Not_constant],
    as that may start there.

    A pointer to a function is not equal to null. Two pointers to functions stop
    the evaluation with [Compares_functions].

    [floating] says whether `a / b` and the other operators of floating types
    stop the evaluation at a division by zero or a NaN, as they do where a
    constant is needed.

    [steps] is how many steps the evaluation can take, in all the calls: each
    statement that is run is a step, and so is each turn of a loop. It is
    [Too_many_steps] if it needs more, which stops a loop that never ends.

    [depth] is how many calls can be nested, [f] itself the first. It is
    [Too_deep] if more are, which stops a recursion that never ends before the
    stack of the compiler is full. If the stack is full before [depth] is
    reached, as it can be for a [depth] of millions, that is [Stack_full]. *)
