type file = {
  before : Driver.analysis;
  after : Driver.analysis;
  replaced : Replaced.t;
}

type place = { path : Path.t; position : Source.Lines.position }

type t =
  | Stands_for_another of {
      spelled : string;
      use : place;
      declared : place option;
    }
  | No_longer_stands_for of {
      spelled : string;
      use : place;
      declared : place option;
    }
  | Would_be_error of {
      path : Path.t;
      position : Source.Lines.position option;
      message : string;
      related : (place * string) list;
    }

let pp_place ppf { path; position = { line; column } } =
  Format.fprintf ppf "`%a:%d:%d`" Path.pp path line column

let message = function
  | Stands_for_another { spelled; use; declared = Some declared } ->
      Format.asprintf "`%s` at %a would stand for what %a declares" spelled
        pp_place use pp_place declared
  | No_longer_stands_for { spelled; use; declared = Some declared } ->
      Format.asprintf "`%s` at %a would no longer stand for what %a declares"
        spelled pp_place use pp_place declared
  | Stands_for_another { spelled; use; declared = None }
  | No_longer_stands_for { spelled; use; declared = None } ->
      Format.asprintf "`%s` at %a would stand for something else" spelled
        pp_place use
  | Would_be_error { path; position; message; related } ->
      let pp_at ppf = function
        | Some position -> pp_place ppf { path; position }
        | None -> Format.fprintf ppf "`%a`" Path.pp path
      in
      let pp_related ppf (place, label) =
        Format.fprintf ppf " (%a: %s)" pp_place place label
      in
      Format.asprintf "it would be an error at %a: %s%a" pp_at position message
        (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_related)
        related

(* {1 Places} *)

let place_before { before = { root; _ }; _ } offset =
  {
    path = root.path;
    position = Source.Lines.position (Source.Lines.of_text root.text) offset;
  }

(* Where one of [files] declares [referent] with the name [spelled]. An alias,
   as `t` of `module t = s;`, declares nothing by its own name. *)
let declaration files ~spelled referent =
  List.find_map
    (fun ({ before = { root; _ }; _ } as file) ->
      Named.places (Lazy.force root.named) referent
      |> List.find_opt (fun ({ span; _ } : Named.place) ->
          String.equal (Source.Span.text root.text span) spelled)
      |> Option.map (fun ({ span; _ } : Named.place) ->
          place_before file span.start))
    files

(* {1 The names of the two checks, side by side} *)

(* The names of one token, which are next to each other in [Name.all]. *)
type group = {
  start : Source.Offset.t;  (** of the token, in the text before *)
  word : string;
  names : Name.t list;
}

(* The names of [analysis] by their token, where [in_before] says where an
   offset of its text is in the text before. *)
let groups analysis ~in_before =
  List.fold_right
    (fun ({ word; name } : Name.spelled_name) groups ->
      let start = in_before name.span.start in
      match groups with
      | group :: rest when Source.Offset.equal group.start start ->
          { group with names = name :: group.names } :: rest
      | _ -> { start; word; names = [ name ] } :: groups)
    (Name.all analysis) []

(* A token that is a name in one of the two checks at least, with what it stands
   for in each. *)
type token = {
  file : file;
  start : Source.Offset.t;  (** in the text before *)
  spelled : string;  (** in the text before, if it is a name there *)
  before : Name.t list;
  after : Name.t list;
}

(* Both lists are in the order of the text, which a rename keeps. *)
let tokens (file : file) =
  let rec merge tokens (before : group list) (after : group list) =
    match (before, after) with
    | [], [] -> List.rev tokens
    | { start; word; names } :: before, now :: after
      when Source.Offset.equal start now.start ->
        merge
          ({ file; start; spelled = word; before = names; after = now.names }
          :: tokens)
          before after
    | { start; word; names } :: before, ([] as after) ->
        merge
          ({ file; start; spelled = word; before = names; after = [] } :: tokens)
          before after
    | { start; word; names } :: before, (now :: _ as after)
      when Source.Offset.compare start now.start < 0 ->
        merge
          ({ file; start; spelled = word; before = names; after = [] } :: tokens)
          before after
    | before, { start; word; names } :: after ->
        merge
          ({ file; start; spelled = word; before = []; after = names } :: tokens)
          before after
  in
  merge []
    (groups file.before ~in_before:Fun.id)
    (groups file.after ~in_before:(Replaced.before file.replaced))

(* A name can stand for one thing of each kind: that of a `using` brings in all
   that have it. *)
type kind = Entity | Module_or_functor | Module_type

let kind_of : Named.referent -> kind = function
  | Symbol _ | Member _ -> Entity
  | Module _ | Functor _ -> Module_or_functor
  | Module_type _ -> Module_type

(* What a token stands for before and after, of one kind. *)
type meaning =
  | Kept of change
  | Lost of Named.referent
  | Gained of Named.referent

and change = { old_referent : Named.referent; new_referent : Named.referent }

let meanings { before; after; _ } =
  let of_kind kind names =
    List.find_map
      (fun ({ referent; _ } : Name.t) ->
        if kind_of referent = kind then Some referent else None)
      names
  in
  List.filter_map
    (fun kind ->
      match (of_kind kind before, of_kind kind after) with
      | Some old_referent, Some new_referent ->
          Some (Kept { old_referent; new_referent })
      | Some referent, None -> Some (Lost referent)
      | None, Some referent -> Some (Gained referent)
      | None, None -> None)
    [ Entity; Module_or_functor; Module_type ]

(* {1 The things of the two checks, one to one} *)

(* Which thing of the one check is which of the other, as the names so far have
   it. *)
type pairing = {
  new_of_old : Named.referent Named.Referent_map.t;
  old_of_new : Named.referent Named.Referent_map.t;
}

let no_pairs =
  {
    new_of_old = Named.Referent_map.empty;
    old_of_new = Named.Referent_map.empty;
  }

(* [pairing] with the two of [change], or [None] if one of them has another
   counterpart already. *)
let pair pairing { old_referent; new_referent } =
  match
    ( Named.Referent_map.find_opt old_referent pairing.new_of_old,
      Named.Referent_map.find_opt new_referent pairing.old_of_new )
  with
  | None, None ->
      Some
        {
          new_of_old =
            Named.Referent_map.add old_referent new_referent pairing.new_of_old;
          old_of_new =
            Named.Referent_map.add new_referent old_referent pairing.old_of_new;
        }
  | Some new_referent', Some old_referent'
    when Named.same new_referent new_referent'
         && Named.same old_referent old_referent' ->
      Some pairing
  | Some _, _ | None, Some _ -> None

(* A name that does not stand for what it did. *)
type changed = { token : token; meaning : meaning }

(* Pairs what each token of [tokens] stands for. [keeps_all] is false where the
   files have errors: a name that stands for nothing is then no clash, as the
   error is what to report. *)
let pair_all ~keeps_all pairing tokens =
  let add (pairing, changed) token =
    List.fold_left
      (fun (pairing, changed) meaning ->
        let clash = (pairing, { token; meaning } :: changed) in
        match meaning with
        | Kept change -> (
            match pair pairing change with
            | Some pairing -> (pairing, changed)
            | None -> clash)
        | Lost _ -> if keeps_all then clash else (pairing, changed)
        | Gained _ -> clash)
      (pairing, changed) (meanings token)
  in
  let pairing, changed = List.fold_left add (pairing, []) tokens in
  (pairing, List.rev changed)

(* What changed in all files, and the pairs of what did not. *)
type comparison = {
  pairing : pairing;
  declarations : changed list;
  uses : changed list;
}

let is_declaration { before; _ } =
  List.exists
    (fun ({ site; _ } : Name.t) ->
      match site with Declares_here _ -> true | Uses_here -> false)
    before

(* The declarations come first, as there a name is known to stand for the same
   thing in both. A use that stands for another thing is then found at the use,
   also where the file of the use comes before that of the declaration. *)
let changed_names ~keeps_all files =
  let declarations, uses =
    List.concat_map tokens files |> List.partition is_declaration
  in
  let pairing, declarations = pair_all ~keeps_all no_pairs declarations in
  let pairing, uses = pair_all ~keeps_all pairing uses in
  { pairing; declarations; uses }

let clash_of_change files ~new_name pairing { token; meaning } =
  let { file; start; spelled; _ } = token in
  let use = place_before file start in
  let declared = Option.and_then (declaration files ~spelled:new_name) in
  let was referent = Named.Referent_map.find_opt referent pairing.old_of_new in
  match meaning with
  | (Kept { new_referent = referent; _ } | Gained referent)
    when Replaced.is_replaced file.replaced start ->
      Stands_for_another { spelled; use; declared = declared (was referent) }
  | Kept { old_referent = referent; _ } | Lost referent ->
      No_longer_stands_for { spelled; use; declared = declared (Some referent) }
  | Gained referent ->
      Stands_for_another { spelled; use; declared = declared (was referent) }

(* {1 Errors} *)

type error = { in_file : file; diagnostic : Source.Diagnostic.t }

let errors files =
  List.concat_map
    (fun (file : file) ->
      List.filter Source.Diagnostic.is_error file.after.diagnostics
      |> List.map (fun diagnostic -> { in_file = file; diagnostic }))
    files

let clash_of_error { in_file; diagnostic = { location; message; related; _ } } =
  let place offset =
    place_before in_file (Replaced.before in_file.replaced offset)
  in
  let position =
    match location with
    | In_file -> None
    | At { start; _ } -> Some (place start).position
  in
  Would_be_error
    {
      path = in_file.before.root.path;
      position;
      message;
      related =
        List.map
          (fun (({ start; _ } : Source.Span.t), label) -> (place start, label))
          related;
    }

(* Where a token starts, in the text before. *)
type token_start = { path : Path.t; start : Source.Offset.t }

module Token_set = Set.Make (struct
  type t = token_start

  let compare a b =
    match Path.compare a.path b.path with
    | 0 -> Source.Offset.compare a.start b.start
    | order -> order
end)

(* Whether the error is at a name that has the new name, but not at one of
   [changed_uses], whose meaning is what to report: it is at a declaration, as
   of a name that is declared twice, or at a use that is ambiguous. *)
let is_at_new_name ~new_name changed_uses
    { in_file = { after = { root; _ }; replaced; _ }; diagnostic } =
  match diagnostic.location with
  | In_file -> false
  | At span ->
      String.equal (Source.Span.text root.text span) new_name
      &&
      let start = Replaced.before replaced span.start in
      not (Token_set.mem { path = root.path; start } changed_uses)

let token_start { token = { file; start; _ }; _ } =
  { path = file.after.root.path; start }

(* Whether the rename changes the name, or it has the new name already. Any
   other name can only change with one of those, or because of an error. *)
let has_new_name ~new_name { token = { file; start; spelled; _ }; _ } =
  Replaced.is_replaced file.replaced start || String.equal spelled new_name

let find ~new_name files =
  let errors = errors files in
  let { pairing; declarations; uses } =
    changed_names ~keeps_all:(List.is_empty errors) files
  in
  let changed_uses = List.map token_start uses |> Token_set.of_list in
  let at_new_name, other_errors =
    List.partition (is_at_new_name ~new_name changed_uses) errors
  in
  let with_new_name, other_changes =
    List.partition (has_new_name ~new_name) (declarations @ uses)
  in
  match (at_new_name, with_new_name, other_errors, other_changes) with
  | error :: _, _, _, _ | [], [], error :: _, _ -> Some (clash_of_error error)
  | [], change :: _, _, _ | [], [], [], change :: _ ->
      Some (clash_of_change files ~new_name pairing change)
  | [], [], [], [] -> None
