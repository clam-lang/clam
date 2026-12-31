type waiting = {
  scope : Modules.t;
  declared : Ty.slot;
  initializer_ : Ast.expr;
  name : Source.Span.t;
}

type progress =
  | Waiting of waiting
  | Being_evaluated of { name : Source.Span.t }
  | Evaluated of Interface_intf.Types.constant option

type t = {
  mutable progress : progress Symbol.Map.t;
  mutable declared : Symbol.t list;  (** the last one first *)
}

let create () = { progress = Symbol.Map.empty; declared = [] }

let wait t symbol waiting =
  t.progress <- Symbol.Map.add symbol (Waiting waiting) t.progress;
  t.declared <- symbol :: t.declared

let find t symbol = Symbol.Map.find_opt symbol t.progress

let set t symbol progress =
  t.progress <- Symbol.Map.add symbol progress t.progress

let declared t = List.rev t.declared
