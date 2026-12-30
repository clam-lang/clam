module Diagnostic = Source.Diagnostic

type reason = Elements of Layout.t | Members of Layout.t

let error ~label ~notes span =
  let limit : Diagnostic.note =
    Note
      "a type must be smaller than 2^60 bytes, as some C compilers accept \
       nothing larger"
  in
  Diagnostic.error span ~label ~notes:(notes @ [ limit ]) "type is too large"

let too_many_elements = error ~label:"too many elements" ~notes:[]

let largest_member ({ size; _ } : Layout.t) =
  error ~notes:[]
    ~label:(Format.asprintf "the largest member, of %a bytes" Z.pp_print size)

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
