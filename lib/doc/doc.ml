type flat = Flat_space | Flat_nothing
type blank = Blank_line | No_blank_line

type node =
  | Empty
  | Text of string
  | Space
  | Line of flat * blank
  | Hardline of blank
  | Line_comment of string
  | Concat of t list
  | Nest of t
  | Group of t

(* What [concat] needs to know of its parts. *)
and ending =
  | Nothing  (** it has no text *)
  | After_comment  (** the last thing in it is a [Line_comment] *)
  | After_text

and t = {
  node : node;
  breaks : bool;  (** whether there is a newline in it in any layout *)
  ending : ending;
}

let leaf node ending = { node; breaks = false; ending }
let empty = leaf Empty Nothing
let text s = { (leaf (Text s) After_text) with breaks = String.contains s '\n' }
let space = leaf Space Nothing
let line = leaf (Line (Flat_space, No_blank_line)) After_text
let softline = leaf (Line (Flat_nothing, No_blank_line)) After_text
let hardline = { (leaf (Hardline No_blank_line) After_text) with breaks = true }

let or_blank_line doc =
  match doc.node with
  | Line (flat, _) -> { doc with node = Line (flat, Blank_line) }
  | Hardline _ -> { doc with node = Hardline Blank_line }
  | Empty | Text _ | Space | Line_comment _ | Concat _ | Nest _ | Group _ ->
      invalid_arg "Doc.or_blank_line: not a line"

let line_comment s = leaf (Line_comment s) After_comment

(* Whatever follows a line comment has to start a new line. *)
let concat docs =
  let breaks, ending =
    docs
    |> List.fold ~init:(false, Nothing) (fun (breaks, before) doc ->
        match (before, doc.ending) with
        | _, Nothing -> (breaks || doc.breaks, before)
        | After_comment, (After_comment | After_text) -> (true, doc.ending)
        | (Nothing | After_text), (After_comment | After_text) ->
            (breaks || doc.breaks, doc.ending))
  in
  { node = Concat docs; breaks; ending }

let nest doc = { doc with node = Nest doc }
let group doc = { doc with node = Group doc }

type width = Columns of int | Unbounded
type indentation = Spaces of int | Tabs of int

(* [depth] is the number of levels of [nest] around a line. *)
let indent_columns indentation ~depth =
  match indentation with Spaces n | Tabs n -> n * depth

let indent_text indentation ~depth =
  match indentation with
  | Spaces n -> String.make (n * depth) ' '
  | Tabs _ -> String.make depth '\t'

type mode = Flat | Broken

(* White space is not written until there is text after it, so that no line ends
   in a space. *)
type pending =
  | No_space
  | One_space
  | Newline of { blank : blank; depth : int }

type output = {
  indentation : indentation;
  buffer : Buffer.t;
  mutable column : int;
  mutable pending : pending;
  mutable in_comment : bool;  (** a line comment was the last thing written *)
}

let next_column out =
  match out.pending with
  | No_space -> out.column
  | One_space -> out.column + 1
  | Newline { depth; _ } -> indent_columns out.indentation ~depth

(* A part of the document that is still to be written. *)
type item = { depth : int; mode : mode; doc : t }

let push_all item docs rest =
  List.fold_right (fun doc rest -> { item with doc } :: rest) docs rest

(* Whether what comes next fits in [room] columns, up to the first place where
   there can be a newline. It looks at no more than what fits. *)
let rec fits room = function
  | _ when room < 0 -> false
  | [] -> true
  | item :: rest -> (
      match (item.doc.node, item.mode) with
      | Empty, _ | Line (Flat_nothing, _), Flat -> fits room rest
      | Text s, _ -> (
          match String.index_opt s '\n' with
          | Some first_line -> first_line <= room
          | None -> fits (room - String.length s) rest)
      | Space, _ | Line (Flat_space, _), Flat -> fits (room - 1) rest
      | Line _, Broken | Hardline _, _ | Line_comment _, _ -> true
      | Concat docs, _ -> fits room (push_all item docs rest)
      | (Nest doc | Group doc), _ -> fits room ({ item with doc } :: rest))

let add_newline out ~blank ~depth =
  Buffer.add_char out.buffer '\n';
  (match blank with
  | Blank_line -> Buffer.add_char out.buffer '\n'
  | No_blank_line -> ());
  Buffer.add_string out.buffer (indent_text out.indentation ~depth)

let write_pending out ~depth =
  match out.pending with
  | _ when Buffer.length out.buffer = 0 -> ()
  | Newline { blank; depth } -> add_newline out ~blank ~depth
  | (No_space | One_space) when out.in_comment ->
      add_newline out ~blank:No_blank_line ~depth
  | One_space -> Buffer.add_char out.buffer ' '
  | No_space -> ()

let column_after s ~start =
  match String.rindex_opt s '\n' with
  | Some newline -> String.length s - newline - 1
  | None -> start + String.length s

let write out ~depth ~in_comment s =
  let start =
    match out.pending with
    | (No_space | One_space) when out.in_comment ->
        indent_columns out.indentation ~depth
    | No_space | One_space | Newline _ -> next_column out
  in
  write_pending out ~depth;
  Buffer.add_string out.buffer s;
  out.column <- column_after s ~start;
  out.pending <- No_space;
  out.in_comment <- in_comment

let request_newline out ~blank ~depth =
  let blank =
    match out.pending with
    | Newline { blank = Blank_line; _ } -> Blank_line
    | Newline { blank = No_blank_line; _ } | No_space | One_space -> blank
  in
  out.pending <- Newline { blank; depth }

let request_space out =
  match out.pending with
  | No_space -> out.pending <- One_space
  | One_space | Newline _ -> ()

(* [rest] is what follows the group, and [mode] that of what is around it. *)
let group_mode out ~width ~mode doc rest =
  match mode with
  | Flat -> Flat
  | Broken ->
      let flat = { depth = 0; mode = Flat; doc } in
      let fits_on_the_line =
        match width with
        | Columns width -> fits (width - next_column out) (flat :: rest)
        | Unbounded -> true
      in
      if (not doc.breaks) && fits_on_the_line then Flat else Broken

let rec render_items out ~width = function
  | [] -> ()
  | ({ depth; mode; doc } as item) :: rest -> (
      let continue = render_items out ~width in
      match (doc.node, mode) with
      | Empty, _ | Line (Flat_nothing, _), Flat -> continue rest
      | Text s, _ ->
          write out ~depth ~in_comment:false s;
          continue rest
      | Line_comment s, _ ->
          write out ~depth ~in_comment:true s;
          continue rest
      | Space, _ | Line (Flat_space, _), Flat ->
          request_space out;
          continue rest
      | Line (_, blank), Broken | Hardline blank, _ ->
          request_newline out ~blank ~depth;
          continue rest
      | Concat docs, _ -> continue (push_all item docs rest)
      | Nest doc, _ -> continue ({ item with depth = depth + 1; doc } :: rest)
      | Group doc, _ ->
          let mode = group_mode out ~width ~mode doc rest in
          continue ({ item with mode; doc } :: rest))

let render ~width ~indentation doc =
  let out =
    {
      indentation;
      buffer = Buffer.create 4096;
      column = 0;
      pending = No_space;
      in_comment = false;
    }
  in
  render_items out ~width [ { depth = 0; mode = Broken; doc } ];
  if Buffer.length out.buffer > 0 then Buffer.add_char out.buffer '\n';
  Buffer.contents out.buffer
