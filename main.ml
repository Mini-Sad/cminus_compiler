(* main.ml - Programme principal du compilateur C- *)

open Ast

(* Affichage d'un type *)
let rec afficher_type t =
  let base = match t.base with
    | Void -> "void"
    | Char -> "char"
    | Int -> "int"
    | Float -> "float"
    | Double -> "double"
  in
  base ^ String.make t.pointeur '*'

(* Affichage d'un operateur binaire *)
let afficher_op = function
  | Plus -> "+" | Moins -> "-" | Mult -> "*" | Div -> "/"
  | Mod -> "%" | Inf -> "<" | Sup -> ">" | InfEq -> "<="
  | SupEq -> ">=" | Egal -> "==" | Diff -> "!=" | Et -> "&&" | Ou -> "||"

(* Affichage d'un operateur d'affectation *)
let afficher_aff = function
  | Affect -> "=" | AffectPlus -> "+=" | AffectMoins -> "-="
  | AffectMult -> "*=" | AffectDiv -> "/=" | AffectMod -> "%="

(* Affichage d'une expression *)
let rec afficher_expr = function
  | Cste (CsteEntiere n) -> string_of_int n
  | Cste (CsteFlottante f) -> string_of_float f
  | Cste (CsteChaine s) -> "\"" ^ s ^ "\""
  | Ident nom -> nom
  | Appel (nom, args) ->
      nom ^ "(" ^ String.concat ", " (List.map afficher_expr args) ^ ")"
  | AccesTab (e1, e2) -> afficher_expr e1 ^ "[" ^ afficher_expr e2 ^ "]"
  | Taille t -> "sizeof(" ^ afficher_type t ^ ")"
  | Deref e -> "*" ^ afficher_expr e
  | Adresse e -> "&" ^ afficher_expr e
  | Cast (t, e) -> "(" ^ afficher_type t ^ ")" ^ afficher_expr e
  | Non e -> "!" ^ afficher_expr e
  | Binaire (op, e1, e2) ->
      "(" ^ afficher_expr e1 ^ " " ^ afficher_op op ^ " " ^ afficher_expr e2 ^ ")"
  | Affectation (op, e1, e2) ->
      afficher_expr e1 ^ " " ^ afficher_aff op ^ " " ^ afficher_expr e2

(* Affichage d'une instruction *)
let rec afficher_instr indent = function
  | Expression e -> indent ^ afficher_expr e ^ ";\n"
  | Vide -> indent ^ ";\n"
  | Bloc (decls, instrs) ->
      indent ^ "{\n" ^
      String.concat "" (List.map (afficher_decl (indent ^ "  ")) decls) ^
      String.concat "" (List.map (afficher_instr (indent ^ "  ")) instrs) ^
      indent ^ "}\n"
  | Retour e -> indent ^ "return " ^ afficher_expr e ^ ";\n"
  | Si (cond, alors, sinon) ->
      indent ^ "if (" ^ afficher_expr cond ^ ")\n" ^
      afficher_instr (indent ^ "  ") alors ^
      (match sinon with
       | Some s -> indent ^ "else\n" ^ afficher_instr (indent ^ "  ") s
       | None -> "")
  | TantQue (cond, corps) ->
      indent ^ "while (" ^ afficher_expr cond ^ ")\n" ^
      afficher_instr (indent ^ "  ") corps
  | Faire (corps, cond) ->
      indent ^ "do\n" ^ afficher_instr (indent ^ "  ") corps ^
      indent ^ "while (" ^ afficher_expr cond ^ ");\n"
  | Pour (init, cond, incr, corps) ->
      indent ^ "for (" ^
      (match init with Some e -> afficher_expr e | None -> "") ^ "; " ^
      (match cond with Some e -> afficher_expr e | None -> "") ^ "; " ^
      (match incr with Some e -> afficher_expr e | None -> "") ^ ")\n" ^
      afficher_instr (indent ^ "  ") corps

(* Affichage d'une declaration *)
and afficher_decl indent d =
  indent ^ afficher_type d.typ ^ " " ^
  String.concat ", " d.noms ^ ";\n"

(* Affichage d'un parametre *)
let afficher_param p =
  afficher_type p.type_param ^ " " ^ p.nom_param

(* Affichage d'une fonction *)
let afficher_fonction f =
  afficher_type f.type_retour ^ " " ^ f.nom_fonc ^ "(" ^
  String.concat ", " (List.map afficher_param f.params) ^ ")\n" ^
  "{\n" ^
  (let (decls, instrs) = f.corps in
   String.concat "" (List.map (afficher_decl "  ") decls) ^
   String.concat "" (List.map (afficher_instr "  ") instrs)) ^
  "}\n"

(* Affichage du programme *)
let afficher_programme prog =
  List.iter (function
    | DeclGlobale d -> print_string (afficher_decl "" d)
    | DefFonction f -> print_string (afficher_fonction f)
  ) prog

(* Programme principal *)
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
    
    print_endline "";
    print_endline "=== Programme reconnu ===";
    print_endline "";
    afficher_programme prog
    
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
