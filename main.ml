(* main.ml - Main compiler program *)

let usage = "Usage: " ^ Sys.argv.(0) ^ " <file.c>"

let () =
  if Array.length Sys.argv <> 2 then begin
    Printf.eprintf "%s\n" usage;
    exit 1
  end;
  
  let filename = Sys.argv.(1) in
  
  (* Open and read file *)
  let ic = open_in filename in
  let lexbuf = Lexing.from_channel ic in
  lexbuf.Lexing.lex_curr_p <- { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = filename };
  
  try
    (* Parse *)
    Printf.printf "Parsing %s...\n" filename;
    let ast = Parser.file Lexer.token lexbuf in
    Printf.printf "✅ Parsing successful!\n\n";
    
    (* Scope check *)
    Printf.printf "Checking scopes...\n";
    Scope.check_scope ast;
    Printf.printf "\n";
    
    (* Type check *)
    Printf.printf "Checking types...\n";
    Typecheck.check_types ast;
    Printf.printf "\n";
    
    Printf.printf "🎉 All checks passed! File is valid C⁻.\n";
    close_in ic
    
  with
  | Lexer.Lexical_error msg ->
      Printf.eprintf "Lexical error: %s\n" msg;
      close_in ic;
      exit 1
  | Parsing.Parse_error ->
      let pos = lexbuf.Lexing.lex_curr_p in
      Printf.eprintf "Parse error at line %d, character %d\n"
        pos.Lexing.pos_lnum
        (pos.Lexing.pos_cnum - pos.Lexing.pos_bol);
      close_in ic;
      exit 1
  | Scope.Scope_error msg ->
      Printf.eprintf "Scope error: %s\n" msg;
      close_in ic;
      exit 1
  | Typecheck.Type_error msg ->
      Printf.eprintf "Type error: %s\n" msg;
      close_in ic;
      exit 1