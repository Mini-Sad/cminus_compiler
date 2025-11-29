(* main.ml - Programme principal du compilateur C- *)

open Ast

let () =
  if Array.length Sys.argv < 2 then begin
    prerr_endline "Usage: cminus <fichier.c>";
    exit 1
  end;
  
  let fichier = Sys.argv.(1) in
  let canal = open_in fichier in
  let lexbuf = Lexing.from_channel canal in
  
  try
    print_endline ("Analyse de: " ^ fichier);
    print_endline "";
    
    let prog = Parser.prog Lexer.token lexbuf in
    print_endline "Analyse syntaxique: OK";
    
    Scope.verifier prog;
    print_endline "Analyse des portees: OK";
    
    Typecheck.verifier prog;
    
  with
  | Failure msg ->
      prerr_endline ("Erreur: " ^ msg);
      exit 1
  | Parsing.Parse_error ->
      let pos = Lexing.lexeme_start_p lexbuf in
      prerr_endline ("Erreur syntaxique ligne " ^ string_of_int pos.Lexing.pos_lnum);
      exit 1
  | Scope.Erreur_portee msg ->
      prerr_endline ("Erreur de portee: " ^ msg);
      exit 1
  | Typecheck.Erreur_type msg ->
      prerr_endline ("Erreur de type: " ^ msg);
      exit 1
