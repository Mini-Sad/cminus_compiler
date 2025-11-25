(* test_parser.ml - Test our parser *)

open Ast

(* Pretty printer for AST *)
let rec print_expr indent = function
  | Const (ConstInt n) -> Printf.printf "%sInt(%d)\n" indent n
  | Const (ConstFloat f) -> Printf.printf "%sFloat(%f)\n" indent f
  | Const (ConstString s) -> Printf.printf "%sString(%s)\n" indent s
  | Var x -> Printf.printf "%sVar(%s)\n" indent x
  | BinOp (Add, e1, e2) ->
      Printf.printf "%sAdd:\n" indent;
      print_expr (indent ^ "  ") e1;
      print_expr (indent ^ "  ") e2
  | BinOp (Mul, e1, e2) ->
      Printf.printf "%sMul:\n" indent;
      print_expr (indent ^ "  ") e1;
      print_expr (indent ^ "  ") e2
  | Assign (Assign, e1, e2) ->
      Printf.printf "%sAssign:\n" indent;
      print_expr (indent ^ "  ") e1;
      print_expr (indent ^ "  ") e2
  | Call (f, args) ->
      Printf.printf "%sCall(%s):\n" indent f;
      List.iter (print_expr (indent ^ "  ")) args
  | _ -> Printf.printf "%s<other expr>\n" indent

let print_statement indent = function
  | Expr e ->
      Printf.printf "%sExprStatement:\n" indent;
      print_expr (indent ^ "  ") e
  | Return e ->
      Printf.printf "%sReturn:\n" indent;
      print_expr (indent ^ "  ") e
  | _ -> Printf.printf "%s<other statement>\n" indent

let print_function f =
  Printf.printf "Function: %s\n" f.fname;
  Printf.printf "  Parameters: %d\n" (List.length f.params);
  let (decls, stmts) = f.body in
  Printf.printf "  Declarations: %d\n" (List.length decls);
  Printf.printf "  Statements: %d\n" (List.length stmts);
  List.iter (print_statement "    ") stmts

let print_toplevel = function
  | GlobalDecl d ->
      Printf.printf "Global declaration: %s\n" (String.concat ", " d.names)
  | FunctionDef f -> print_function f

let () =
  (* Test with a simple C⁻ program *)
  let input = "
    int x, y;
    
    int add(int a, int b) {
      return a + b;
    }
    
    int main() {
      x = 5;
      y = add(x, 3);
      return 0;
    }
  " in
  
  let lexbuf = Lexing.from_string input in
  
  try
    let ast = Parser.file Lexer.token lexbuf in
    Printf.printf "=== Parsed successfully! ===\n\n";
    List.iter print_toplevel ast
  with
  | Lexer.Lexical_error msg ->
      Printf.eprintf "Lexical error: %s\n" msg
  | Parsing.Parse_error ->
      Printf.eprintf "Parse error at line %d\n" lexbuf.Lexing.lex_curr_p.Lexing.pos_lnum