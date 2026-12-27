open Core

let%expect_test "functions of two modules with one name" =
  let symbol module_ name =
    Symbol.make (Symbol.Module_id.built_in module_) ~index:0 name
  in
  let signature = { params = []; result = Void; is_variadic = false } in
  let main = symbol "main" "f" in
  let called = [ Native (symbol "a" "f"); Native (symbol "a" "g") ] in
  let span = Source.Span.make 0 1 in
  let call global : stmt =
    let callee = Function_at (Constant (Function { global; signature })) in
    { kind = Call { result = None; callee; args = [] }; span }
  in
  let import global = Import_function (global, signature) in
  Format.printf "%a" Core_text.pp
    {
      file = Path.of_string "main.clm";
      adts = Symbol.Body_id.Map.empty;
      imports = List.map import (Native main :: called);
      headers = [];
      variables = [];
      functions =
        [
          {
            symbol = main;
            params = [];
            result = Void;
            body = List.map call called;
            span;
            closing_brace = span;
          };
        ];
    };
  [%expect
    {|
    import void a::f#0();
    import void g();

    void main::f#0() {
      a::f#0();
      g();
    }
    |}]
