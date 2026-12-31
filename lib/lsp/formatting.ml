module Types = Linol.Lsp.Types

let fallback ({ tabSize; insertSpaces; _ } : Types.FormattingOptions.t) :
    Formatter.Options.t =
  {
    width = Formatter.Options.default.width;
    indentation = (if insertSpaces then Spaces tabSize else Tabs tabSize);
  }

let cannot_read_editorconfig path message =
  Format.asprintf "cannot read the .editorconfig of %a: %s" Path.pp path message

let replace_whole encoding text formatted =
  let whole =
    Source.Span.make Source.Offset.start_of_file
      (Source.Offset.end_of_text text)
  in
  let range = Text_pos.range (Text_pos.make encoding text) whole in
  [ Types.TextEdit.create ~range ~newText:formatted ]

(* The message of each error, with its line, as the editor shows only the
   message of a failed request. *)
let messages text errors =
  let lines = Source.Lines.of_text text in
  let with_line (error : Source.Diagnostic.t) =
    match error.location with
    | At span ->
        Format.sprintf "line %d: %s"
          (Source.Lines.position lines span.start).line error.message
    | In_file -> error.message
  in
  String.concat "\n" (List.map with_line errors)

let format_with encoding options text =
  match Formatter.format options text with
  | Formatted formatted when String.equal formatted text -> Ok []
  | Formatted formatted -> Ok (replace_whole encoding text formatted)
  | Turned_off | Invalid _ -> Ok []
  | Wrong_comment errors -> Error (messages text errors)
  | exception Formatter.Changed_program ->
      Error
        "the formatter would change the program, which is a bug in it: nothing \
         was changed"

let edits encoding editor path text =
  match Editorconfig.for_file path with
  | editorconfig ->
      let options =
        Formatter.Options.with_editorconfig editorconfig (fallback editor)
      in
      format_with encoding options text
  | exception Sys_error message -> Error (cannot_read_editorconfig path message)
  | exception Unix.Unix_error (error, _, _) ->
      Error (cannot_read_editorconfig path (Unix.error_message error))
