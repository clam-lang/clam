module Types = Linol.Lsp.Types

let fallback ({ tabSize; insertSpaces; _ } : Types.FormattingOptions.t) :
    Formatter.Options.t =
  {
    width = Formatter.Options.default.width;
    indentation = (if insertSpaces then Spaces tabSize else Tabs tabSize);
  }

let cannot_read_editorconfig path message =
  Format.asprintf "cannot read the .editorconfig of %a: %s" Path.pp path message

(* The most lines that the diff removes and adds before it gives up and replaces
   all from the first line that changed to the last one. Its time grows with the
   size of the file times this, so it stays linear in the size of the file
   however many lines change. Formatting changes few lines, or all of them when
   the indentation changes, and those get one edit anyway. *)
let max_distance = 1000

(* An edit for each run of lines that changed, so that the editor keeps the
   cursor, the folds and the marks in the others. *)
let edits_between encoding text formatted =
  let positions = Text_pos.make encoding text in
  Line_diff.hunks ~max_distance ~from:text ~into:formatted
  |> List.map (fun ({ replaced; replacement } : Line_diff.hunk) ->
      Types.TextEdit.create
        ~range:(Text_pos.range positions replaced)
        ~newText:replacement)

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
  | Formatted formatted -> Ok (edits_between encoding text formatted)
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
