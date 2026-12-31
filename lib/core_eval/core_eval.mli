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
  | Unset  (** as in `int x;`, which is an error to read *)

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
  | Text of { element : Integer.t; units : int list }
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
  adts : Core.adt Symbol.Body_id.Map.t;
      (** the structs, unions and enum unions that [fn] names *)
}
(** A function to run. [Lower.function_alone] makes one. *)

(** Why an evaluation stops at a statement. *)
type problem =
  | Undefined of Arithmetic.undefined
      (** a check that fails, as `1 / 0`, or `xs[4]` of an `int[4]` *)
  | No_case  (** a `switch` on an enum with a value that no `case` has *)
  | Unset_value  (** a read of a part that was never given a value *)
  | Freed  (** a pointer to a local whose block has ended *)
  | Reinterpreted
      (** a cast of a pointer to an integer or to a pointer to another type, as
          `(float* )(&i)`, or of an integer to a pointer *)
  | Inactive_member
      (** a read of a member of a union, or of a case of an enum union, that is
          not the one that it holds *)
  | Volatile  (** a read or a write of a `volatile` place *)
  | Writes_text  (** a write to a string literal, through a cast *)
  | Not_constant
      (** what is known only when the program runs: an [Alignment] as a number,
          or an order between pointers to different objects *)

(** Whether a function is known to be another than every other function of
    another name. Before [Mono], two names of Clam can stand for one function:

    {v
    module counter {
        int get() { return 1; }
    }

    module type Getter { int get(); }

    module viewed : Getter = counter;   viewed::get is counter::get
    v} *)
type identity =
  | Defined_here
      (** a function that the module defines, by its body or by a declaration
          that its body is for, in the file or in a module with a body in it:
          `counter::get` *)
  | May_be_another
      (** a name that may stand for a function of another name: `viewed::get`, a
          function that a functor makes or that another module has, and one of C
      *)

(** Why an evaluation stops. ['stop] is what [find] gives for a function that
    cannot be run. *)
type 'stop failure =
  | Failed of { problem : problem; at : Source.Span.t }
      (** at the statement whose span is [at], in the innermost function *)
  | Maybe_same_function of {
      left : Core.global;
      right : Core.global;
      at : Source.Span.t;
    }
      (** a comparison of two pointers to functions of different names, at the
          statement [at], where one of them is [May_be_another]. Whether they
          are one function is not known before [Mono], and so neither is the
          result. *)
  | Too_many_steps
  | Stopped of 'stop

val default_steps : int
(** [default_steps] is how many steps an evaluation can take if
    `-fconstexpr-steps=N` does not say: 1048576, as in clang. *)

val call :
  steps:int ->
  find:(Core.global -> (function_, 'stop) result) ->
  identity:(Core.global -> identity) ->
  function_ ->
  value list ->
  (value, 'stop failure) result
(** [call ~steps ~find ~identity f args] is the result of calling [f] with
    [args], one for each parameter. A function that returns `void` gives
    [Filled Zero].

    [find] gives the functions that [f] calls. A call of one that it gives an
    [Error] for stops the evaluation with that. It is asked for every function
    that is called, by its name or through a pointer, and only it knows whether
    the function can run at compile time.

    [identity] says which functions the module defines. Two pointers to one name
    are equal, and a pointer to a function is not equal to null. Two pointers to
    functions of different names are not equal if both are [Defined_here], and
    stop the evaluation with [Maybe_same_function] otherwise.

    [steps] is how many steps the evaluation can take, in all the calls: each
    statement that is run is a step, and so is each turn of a loop. It is
    [Too_many_steps] if it needs more, which stops a loop that never ends. *)
