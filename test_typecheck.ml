(* test_typecheck.ml - Test type checking *)

open Ast

let test_good = "
  int x;
  float y;
  
  int add(int a, int b) {
    return a + b;
  }
  
  int main() {
    int z;
    z = add(5, 10);
    x = z + 100;
    return 0;
  }
"

let test_type_mismatch = "
  int main() {
    int x;
    float y;
    x = x + y;  // ERROR: can't add int and float!
    return 0;
  }
"

let test_modulo_float = "
  int main() {
    float x;
    float y;
    x = x % y;  // ERROR: modulo requires int!
    return 0;
  }
"

let test_deref_non_pointer = "
  int main() {
    int x;
    int y;
    y = *x;  // ERROR: can't dereference int!
    return 0;
  }
"

let test_array_access = "
  int main() {
    int* arr;
    int i;
    int x;
    x = arr[i];  // OK: pointer indexed by int
    return 0;
  }
"

let test_array_bad_index = "
  int main() {
    int* arr;
    float f;
    int x;
    x = arr[f];  // ERROR: index must be int!
    return 0;
  }
"

let test_function_args = "
  int foo(int a, float b) {
    return 0;
  }
  
  int main() {
    foo(5, 3.14);  // OK
    foo(1, 2);   // ERROR: wrong argument types!
    (* foo(1.5, 2.7);  // ERROR: wrong argument types! *)
    return 0;
  }
"

let test input description =
  Printf.printf "\n=== Testing: %s ===\n" description;
  let lexbuf = Lexing.from_string input in
  try
    let ast = Parser.file Lexer.token lexbuf in
    Typecheck.check_types ast;
    Printf.printf "Result: PASS ✅\n"
  with
  | Typecheck.Type_error msg ->
      Printf.printf "Result: Type error (expected): %s\n" msg
  | Lexer.Lexical_error msg ->
      Printf.printf "Result: Lexical error: %s\n" msg
  | Parsing.Parse_error ->
      Printf.printf "Result: Parse error\n"

let () =
  test test_good "Good program";
  test test_type_mismatch "Type mismatch in arithmetic";
  test test_modulo_float "Modulo with float";
  test test_deref_non_pointer "Dereference non-pointer";
  test test_array_access "Valid array access";
  test test_array_bad_index "Array with float index";
  test test_function_args "Function argument type mismatch"