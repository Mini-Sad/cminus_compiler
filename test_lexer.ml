(* test_lexer.ml - Test our lexer *)

open Tokens

let print_token = function
  | INT -> print_endline "INT"
  | IDENT s -> Printf.printf "IDENT(%s)\n" s
  | INT_CONST n -> Printf.printf "INT_CONST(%d)\n" n
  | PLUS -> print_endline "PLUS"
  | SEMICOLON -> print_endline "SEMICOLON"
  | EOF -> print_endline "EOF"
  | _ -> print_endline "OTHER TOKEN"

let () =
  let input = "int x = 42 + 5;" in
  let lexbuf = Lexing.from_string input in
  
  let rec loop () =
    let tok = Lexer.token lexbuf in
    print_token tok;
    if tok <> EOF then loop ()
  in
  loop ()