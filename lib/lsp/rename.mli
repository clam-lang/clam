(** Answers the two requests of a rename, with {!Semantic.Rename}. An editor
    sends [textDocument/prepareRename] when the user asks to rename the name
    under the cursor, and [textDocument/rename] once the user has typed the new
    name:

    {v
    // ord.clmi, open                       the cursor on `compare`
    module type Ord {
        type Key;
        int compare(Key a, Key b);          prepare: 3:9-3:16
    }
    // main.clm, open
    module ord = #include "ord";
    module ints {
        type Key = int;
        int compare(int a, int b) { return a - b; }
    }
    module s : ord::Ord<Key = int> = ints;
    v}

    Renaming it to `order` gives an edit of `ord.clmi` at 3:9-3:16 and one of
    `main.clm` at 4:9-4:16, in lines and columns from 1. A refusal is the
    message of {!Semantic.Rename.refusal_message}. *)

val prepare :
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  (Linol.Lsp.Types.Range.t, string) result
(** [prepare workspace doc position] is the range of the name at [position] in
    the file of [doc], or why it cannot be renamed, as far as
    {!Semantic.Rename.prepare} can tell without the new name and the other
    files. *)

val edit :
  Semantic.Workspace.t ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  new_name:string ->
  (Linol.Lsp.Types.WorkspaceEdit.t, string) result
(** [edit workspace doc position ~new_name] is what renaming the name at
    [position] in the file of [doc] to [new_name] changes, in each file, or why
    it cannot. Each range is counted in the text that {!Semantic.Rename.at} read
    the file at, which for a file open in the editor is its text there, saved or
    not. A file open in the editor has the URI that the editor gave it
    ({!Document.uri_of}). *)
