(* lexer.mll - Lexical analyzer for C⁻ *)

{
  (* open Tokens  Use our token type *)
  open Parser  (* Use parser's token type *)
  
  (* Helper function to handle errors *)
  exception Lexical_error of string
  
  let error msg = raise (Lexical_error msg)
  
  (* Keywords table - maps strings to tokens *)
  let keyword_table = Hashtbl.create 20
  let () =
    List.iter (fun (kwd, tok) -> Hashtbl.add keyword_table kwd tok)
      [
        "void", VOID;
        "char", CHAR;
        "int", INT;
        "float", FLOAT;
        "double", DOUBLE;
        "signed", SIGNED;
        "unsigned", UNSIGNED;
        "short", SHORT;
        "long", LONG;
        "if", IF;
        "else", ELSE;
        "while", WHILE;
        "do", DO;
        "for", FOR;
        "return", RETURN;
        "sizeof", SIZEOF;
      ]
  
  (* Check if identifier is a keyword *)
  let id_or_keyword s =
    try Hashtbl.find keyword_table s
    with Not_found -> IDENT s
}

(* ============ REGULAR EXPRESSIONS ============ *)

(* Whitespace *)
let space = [' ' '\t' '\r']
let newline = '\n'

(* Identifiers: start with letter or _, then letter, digit, or _ *)
let letter = ['a'-'z' 'A'-'Z']
let digit = ['0'-'9']
let ident = (letter | '_') (letter | digit | '_')*

(* Integer constants *)
let decimal = ['1'-'9'] digit*           (* 123, 42 *)
let octal = '0' ['0'-'7']*                (* 077, 0123 *)
let hex = '0' ['x' 'X'] ['0'-'9' 'a'-'f' 'A'-'F']+  (* 0x2A, 0XFF *)

(* Floating point constants - this is complex! *)
let sign = ['+' '-']
let exponent = ['e' 'E'] sign? digit+
let float_1 = digit+ '.' digit* exponent?     (* 3.14, 2.e5 *)
let float_2 = digit* '.' digit+ exponent?     (* .5, 0.5e-3 *)
let float_3 = digit+ exponent                  (* 1e10 *)

(* ============ LEXER RULES ============ *)

rule token = parse
  (* Whitespace - skip it *)
  | space+     { token lexbuf }
  | newline    { Lexing.new_line lexbuf; token lexbuf }
  
  (* Comments - skip them *)
  | "//"       { line_comment lexbuf }
  | "/*"       { block_comment lexbuf }
  
  (* Preprocessor directives - skip them *)
  | '#'        { preprocessor lexbuf }
  
  (* Keywords and identifiers *)
  | ident as id { id_or_keyword id }
  
  (* Integer constants *)
  | sign? decimal as n  { INT_CONST (int_of_string n) }
  | sign? octal as n    { INT_CONST (int_of_string n) }
  | sign? hex as n      { INT_CONST (int_of_string n) }
  
  (* Float constants *)
  | sign? (float_1 | float_2 | float_3) as f
      { FLOAT_CONST (float_of_string f) }
  
  (* String constants *)
  | '"'        { STRING_CONST (string_literal (Buffer.create 256) lexbuf) }
  
  (* Operators - be careful with order! *)
  | "+="       { PLUS_ASSIGN }
  | "-="       { MINUS_ASSIGN }
  | "*="       { STAR_ASSIGN }
  | "/="       { SLASH_ASSIGN }
  | "%="       { PERCENT_ASSIGN }
  | "=="       { EQ }
  | "!="       { NE }
  | "<="       { LE }
  | ">="       { GE }
  | "&&"       { AND }
  | "||"       { OR }
  | "+"        { PLUS }
  | "-"        { MINUS }
  | "*"        { STAR }
  | "/"        { SLASH }
  | "%"        { PERCENT }
  | "<"        { LT }
  | ">"        { GT }
  | "!"        { NOT }
  | "="        { ASSIGN }
  | "&"        { AMPERSAND }
  
  (* Punctuation *)
  | "("        { LPAREN }
  | ")"        { RPAREN }
  | "{"        { LBRACE }
  | "}"        { RBRACE }
  | "["        { LBRACKET }
  | "]"        { RBRACKET }
  | ";"        { SEMICOLON }
  | ","        { COMMA }
  
  (* End of file *)
  | eof        { EOF }
  
  (* Unknown character - error! *)
  | _ as c     { error ("Unexpected character: " ^ String.make 1 c) }

(* ============ HELPER RULES ============ *)

(* Line comment: read until end of line *)
and line_comment = parse
  | newline    { Lexing.new_line lexbuf; token lexbuf }
  | eof        { EOF }
  | _          { line_comment lexbuf }

(* Block comment: read until */ *)
and block_comment = parse
  | "*/"       { token lexbuf }
  | newline    { Lexing.new_line lexbuf; block_comment lexbuf }
  | eof        { error "Unterminated comment" }
  | _          { block_comment lexbuf }

(* Preprocessor directive: read until end of line *)
and preprocessor = parse
  | newline    { Lexing.new_line lexbuf; token lexbuf }
  | eof        { EOF }
  | _          { preprocessor lexbuf }

(* String literal: read until closing '"' *)
and string_literal buf = parse
  | '"'        { Buffer.contents buf }
  | "\\\"" { Buffer.add_char buf '"'; string_literal buf lexbuf }
  | "\\\\"     { Buffer.add_char buf '\\'; string_literal buf lexbuf }
  | "\\n"      { Buffer.add_char buf '\n'; string_literal buf lexbuf }
  | "\\t"      { Buffer.add_char buf '\t'; string_literal buf lexbuf }
  | newline    { error "String literal cannot contain newline" }
  | eof        { error "Unterminated string literal" }
  | _ as c     { Buffer.add_char buf c; string_literal buf lexbuf }