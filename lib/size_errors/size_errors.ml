module Diagnostic = Source.Diagnostic

type reason = Elements of Layout.t | Members of Layout.t

let limit : Diagnostic.note =
  Note
    "a type must be smaller than 2^60 bytes, as some C compilers accept \
     nothing larger"

let error ~label ~notes span =
  Diagnostic.error span ~label ~notes:(notes @ [ limit ]) "type is too large"

let too_many_elements = error ~label:"too many elements" ~notes:[]

let largest_member ({ size; _ } : Layout.t) =
  error ~notes:[]
    ~label:(Format.asprintf "the largest member, of %a bytes" Z.pp_print size)

type header_struct = { name : string option; header : string }

let member_of { name; header } =
  let struct_ =
    match name with
    | Some name -> Format.asprintf "`%s`" name
    | None -> "an unnamed struct"
  in
  Diagnostic.Note
    (Format.asprintf "it is the type of a member of %s in `%s`" struct_ header)

let used_by_file ?in_struct pp ty =
  let type_ = Diagnostic.Note (Format.asprintf "the type is `%a`" pp ty) in
  let struct_ = Option.map member_of in_struct |> Option.to_list in
  Diagnostic.file_error
    ~notes:((type_ :: struct_) @ [ limit ])
    "this module uses a type that is too large"

let made_by_application ?only_in_code_of pp ty reason =
  let why, part, ({ size; _ } : Layout.t) =
    match reason with
    | Elements element -> ("which has too many elements", "an element", element)
    | Members largest ->
        ("whose members are too large together", "the largest member", largest)
  in
  let part_size =
    Diagnostic.Note (Format.asprintf "%s has %a bytes" part Z.pp_print size)
  in
  let where =
    only_in_code_of
    |> Option.map (fun functor_ ->
        Diagnostic.Note
          (Format.asprintf "only the code of `%s` has this type" functor_))
    |> Option.to_list
  in
  error
    ~label:(Format.asprintf "makes `%a`, %s" pp ty why)
    ~notes:(part_size :: where)

let not_in_c : Diagnostic.note =
  Note "standard C has no type of size 0, and an empty struct has size 1 in C++"

let has_size_zero pp ty =
  Diagnostic.error ~label:"has size 0"
    ~notes:[ not_in_c; Help (Format.asprintf "use a pointer: `%a*`" pp ty) ]

let zero_passed_to_c pp ty span =
  has_size_zero pp ty span "C cannot take or return a value of size 0"

let variadic pp ty =
  Format.asprintf "cannot pass `%a` to a variadic function" pp ty

let zero_for_dots pp ty span = has_size_zero pp ty span (variadic pp ty)

let zero_for_dots_in_code_of functor_ pp ty span =
  let passes_one =
    Format.asprintf "the code of `%s` passes one to a variadic function"
      functor_
  in
  Diagnostic.error span
    ~label:(Format.asprintf "makes `%a`, which has size 0" pp ty)
    ~notes:[ Note passes_one; not_in_c ]
    (variadic pp ty)
