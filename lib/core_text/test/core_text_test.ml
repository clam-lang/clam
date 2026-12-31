open Core

let%expect_test "text of each type of character" =
  let print element units =
    Format.printf "%a@." Core_text.pp_operand
      (Constant (Text { element; units = Iarray.of_list units }))
  in
  let ascii = [ 0x68; 0x69; 0 ] in
  let wide = [ 0xe9; 0xd800; 0xdc00; 0xffff ] in
  print (Plain_char Signed) (ascii @ [ 0xff ]);
  print (Plain_char Unsigned) (ascii @ [ 0xff ]);
  print (Ranked (Char, Unsigned)) (ascii @ [ 0xff ]);
  print (Ranked (Short, Unsigned)) (ascii @ wide);
  print (Ranked (Int, Unsigned)) (ascii @ wide @ [ 0x7fffffff ]);
  print (Ranked (Int, Signed)) (ascii @ wide @ [ 0x7fffffff ]);
  print (Ranked (Short, Unsigned)) [];
  [%expect
    {|
    c"hi\000\377"
    c"hi\000\377"
    cu8"hi\000\377"
    cu"hi\000\351\U0000D800\U0000DC00\U0000FFFF"
    cU"hi\000\351\U0000D800\U0000DC00\U0000FFFF\U7FFFFFFF"
    cL"hi\000\351\U0000D800\U0000DC00\U0000FFFF\U7FFFFFFF"
    cu""
    |}]

let%expect_test "functions of two modules with one name" =
  let symbol module_ name =
    Symbol.make (Symbol.Module_id.built_in module_) ~index:0 name
  in
  let signature =
    { params = Iarray.of_list []; result = Void; is_variadic = false }
  in
  let main = symbol "main" "f" in
  let called = [ Native (symbol "a" "f"); Native (symbol "a" "g") ] in
  let span =
    Source.Span.make (Source.Offset.of_int 0) (Source.Offset.of_int 1)
  in
  let call global : stmt =
    let callee = Constant (Function { global; signature }) in
    { kind = Call { result = None; callee; args = [] }; span }
  in
  let import global = Import_function (global, signature) in
  Format.printf "%a" Core_text.pp
    {
      file = Path.of_string "main.clm";
      adts = Symbol.Body_id.Map.empty;
      declared = Symbol.Body_id.Map.empty;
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
            file = Path.of_string "main.clm";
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
