(* test_scope.ml - Test scope checking *)

open Ast

let test_program_good = "
  int x, y;
  
  int add(int a, int b) {
    return a + b;
  }
  
  int main() {
    int z;
    z = add(x, y);
    return z;
  }
"

let test_program_bad = "
  int main() {
    x = 5;  // ERROR: x not declared!
    return 0;
  }
"

let test_program_block = "
  int main() {
    int x;
    x = 5;
    {
      int y;
      y = x + 10;  // OK: both x and y visible
    }
    y = 20;  // ERROR: y not in scope!
  }
"

let test input description =
  Printf.printf "\n=== Testing: %s ===\n" description;
  let lexbuf = Lexing.from_string input in
  try
    let ast = Parser.file Lexer.token lexbuf in
    Scope.check_scope ast;
    Printf.printf "Result: PASS ✅\n"
  with
  | Scope.Scope_error msg ->
      Printf.printf "Result: Scope error (expected): %s\n" msg
  | Lexer.Lexical_error msg ->
      Printf.printf "Result: Lexical error: %s\n" msg
  | Parsing.Parse_error ->
      Printf.printf "Result: Parse error\n"

let () =
  test test_program_good "Good program - should pass";
  test test_program_bad "Bad program - undeclared variable";
  test test_program_block "Block scope - variable out of scope"