(* typecheck.ml - Verification des types pour C- *)

open Ast

exception Erreur_type of string

(* Types simplifies *)
type type_simple = TEntier | TFlottant | TVoid | TPointeur of type_simple

(* Conversion d'un ctype vers un type simple *)
let rec simplifier_type t =
  if t.pointeur > 0 then
    TPointeur (simplifier_type { t with pointeur = t.pointeur - 1 })
  else match t.base with
    | Void -> TVoid
    | Char | Int -> TEntier
    | Float | Double -> TFlottant

(* Affichage d'un type *)
let rec string_of_type = function
  | TEntier -> "int"
  | TFlottant -> "float"
  | TVoid -> "void"
  | TPointeur t -> string_of_type t ^ "*"

(* Comparaison de types *)
let rec types_egaux t1 t2 = match t1, t2 with
  | TEntier, TEntier | TFlottant, TFlottant | TVoid, TVoid -> true
  | TPointeur t1', TPointeur t2' -> types_egaux t1' t2'
  | _ -> false

(* Environnement de typage *)
type info_symbole = 
  | Var of type_simple
  | Fonc of type_simple * (type_simple * string) list

type env = (string, info_symbole) Hashtbl.t list

let env_vide () = []
let ouvrir_portee env = Hashtbl.create 16 :: env

let rec chercher nom = function
  | [] -> None
  | portee :: reste ->
      (try Some (Hashtbl.find portee nom)
       with Not_found -> chercher nom reste)

let ajouter nom info env = match env with
  | [] -> failwith "Erreur interne"
  | portee :: _ -> Hashtbl.add portee nom info

(* Typage d'une expression *)
let rec typer_expr env = function
  | Cste c -> (match c with
      | CsteEntiere _ -> TEntier
      | CsteFlottante _ -> TFlottant
      | CsteChaine _ -> TPointeur TEntier)
  | Ident nom -> (match chercher nom env with
      | Some (Var t) -> t
      | _ -> raise (Erreur_type ("Variable non declaree: " ^ nom)))
  | Appel (nom, args) -> (match chercher nom env with
      | Some (Fonc (ret, params)) ->
          if List.length args <> List.length params then
            raise (Erreur_type ("Nombre d'arguments incorrect pour " ^ nom));
          List.iter2 (fun arg (pt, _) ->
            let ta = typer_expr env arg in
            if not (types_egaux ta pt) then
              raise (Erreur_type "Type d'argument incorrect")
          ) args params;
          ret
      | _ -> raise (Erreur_type ("Fonction non declaree: " ^ nom)))
  | AccesTab (e1, e2) ->
      let t2 = typer_expr env e2 in
      if not (types_egaux t2 TEntier) then
        raise (Erreur_type "Indice de tableau doit etre entier");
      (match typer_expr env e1 with
       | TPointeur t -> t
       | _ -> raise (Erreur_type "Acces tableau sur non-pointeur"))
  | Taille _ -> TEntier
  | Deref e -> (match typer_expr env e with
      | TPointeur t -> t
      | _ -> raise (Erreur_type "Dereferencement de non-pointeur"))
  | Adresse e -> TPointeur (typer_expr env e)
  | Cast (t, e) -> let _ = typer_expr env e in simplifier_type t
  | Non e ->
      if not (types_egaux (typer_expr env e) TEntier) then
        raise (Erreur_type "Negation logique requiert un entier");
      TEntier
  | Binaire (op, e1, e2) ->
      let t1 = typer_expr env e1 and t2 = typer_expr env e2 in
      (match op with
       | Plus | Moins | Mult | Div ->
           if not (types_egaux t1 t2) then
             raise (Erreur_type "Types incompatibles");
           t1
       | Mod ->
           if not (types_egaux t1 TEntier && types_egaux t2 TEntier) then
             raise (Erreur_type "Modulo requiert des entiers");
           TEntier
       | Et | Ou ->
           if not (types_egaux t1 TEntier && types_egaux t2 TEntier) then
             raise (Erreur_type "Operateurs logiques requierent des entiers");
           TEntier
       | Inf | Sup | InfEq | SupEq | Egal | Diff -> TEntier)
  | Affectation (_, e1, e2) ->
      let t1 = typer_expr env e1 and t2 = typer_expr env e2 in
      if not (types_egaux t1 t2) then
        raise (Erreur_type "Types incompatibles dans l'affectation");
      t1

(* Verification d'une instruction *)
let rec verif_instr env ret_type = function
  | Expression e -> let _ = typer_expr env e in ()
  | Vide -> ()
  | Bloc (decls, instrs) ->
      let env' = ouvrir_portee env in
      List.iter (fun d ->
        let t = simplifier_type d.typ in
        List.iter (fun n -> ajouter n (Var t) env') d.noms
      ) decls;
      List.iter (verif_instr env' ret_type) instrs
  | Retour e ->
      let t = typer_expr env e in
      if not (types_egaux t ret_type) then
        raise (Erreur_type "Type de retour incorrect")
  | Si (cond, alors, sinon) ->
      let tc = typer_expr env cond in
      if not (types_egaux tc TEntier) then
        raise (Erreur_type "Condition doit etre entiere");
      verif_instr env ret_type alors;
      (match sinon with Some s -> verif_instr env ret_type s | None -> ())
  | TantQue (cond, corps) ->
      let tc = typer_expr env cond in
      if not (types_egaux tc TEntier) then
        raise (Erreur_type "Condition doit etre entiere");
      verif_instr env ret_type corps
  | Faire (corps, cond) ->
      verif_instr env ret_type corps;
      let tc = typer_expr env cond in
      if not (types_egaux tc TEntier) then
        raise (Erreur_type "Condition doit etre entiere")
  | Pour (init, cond, incr, corps) ->
      (match init with Some e -> let _ = typer_expr env e in () | None -> ());
      (match cond with
       | Some e ->
           if not (types_egaux (typer_expr env e) TEntier) then
             raise (Erreur_type "Condition doit etre entiere")
       | None -> ());
      (match incr with Some e -> let _ = typer_expr env e in () | None -> ());
      verif_instr env ret_type corps

(* Verification d'une fonction *)
let verif_fonction env f =
  let ret_type = simplifier_type f.type_retour in
  let env' = ouvrir_portee env in
  List.iter (fun p ->
    ajouter p.nom_param (Var (simplifier_type p.type_param)) env'
  ) f.params;
  let (decls, instrs) = f.corps in
  List.iter (fun d ->
    let t = simplifier_type d.typ in
    List.iter (fun n -> ajouter n (Var t) env') d.noms
  ) decls;
  List.iter (verif_instr env' ret_type) instrs

(* Verification du programme *)
let verifier prog =
  let env = ouvrir_portee (env_vide ()) in
  (* Premier passage: collecter declarations *)
  List.iter (function
    | DeclGlobale d ->
        let t = simplifier_type d.typ in
        List.iter (fun n -> ajouter n (Var t) env) d.noms
    | DefFonction f ->
        let ret = simplifier_type f.type_retour in
        let params = List.map (fun p -> (simplifier_type p.type_param, p.nom_param)) f.params in
        ajouter f.nom_fonc (Fonc (ret, params)) env
  ) prog;
  (* Deuxieme passage: verifier les fonctions *)
  List.iter (function
    | DeclGlobale _ -> ()
    | DefFonction f -> verif_fonction env f
  ) prog;
  print_endline "Verification des types: OK"
