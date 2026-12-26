open Core

let%expect_test "functions of two modules with one name" =
  let symbol module_ name =
    Symbol.make (Symbol.Module_id.built_in module_) ~index:0 name
  in
  let signature = { params = []; result = None; is_variadic = false } in
  let main = symbol "main" "f" in
  let called = [ Native (symbol "a" "f"); Native (symbol "a" "g") ] in
  let call global = Call { result = None; callee = Direct global; args = [] } in
  let import global = Import_function (global, signature) in
  Format.printf "%a" Core_text.pp
    {
      file = Path.of_string "main.clm";
      structs = Symbol.Body_id.Map.empty;
      imports = List.map import (Native main :: called);
      headers = [];
      variables = [];
      functions =
        [
          {
            symbol = main;
            params = [];
            result = None;
            body = List.map call called;
          };
        ];
    };
  [%expect
    {|
    import void a.f#0();
    import void g();

    void main.f#0() {
      a.f#0();
      g();
    }
    |}]
