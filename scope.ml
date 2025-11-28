(* scope.ml - Verification des portees pour C- *)

open Ast

exception Erreur_portee of string

(* Table des symboles: liste de portees, chaque portee est une table de hachage *)
type env = (string, unit) Hashtbl.t list

(* Creer un environnement vide *)
let env_vide () : env = []

(* Ajouter une nouvelle portee *)
let ouvrir_portee env = Hashtbl.create 16 :: env

(* Chercher un symbole dans l'environnement *)
let rec chercher nom = function
  | [] -> false
  | portee :: reste ->
      if Hashtbl.mem portee nom then true
      else chercher nom reste

(* Ajouter un symbole dans la portee courante *)
let ajouter nom env =
  match env with
  | [] -> failwith "Erreur interne: environnement vide"
  | portee :: _ ->
      if Hashtbl.mem portee nom then
        raise (Erreur_portee ("Variable deja declaree: " ^ nom))
      else
        Hashtbl.add portee nom ()

(* Verifier qu'un symbole est declare *)
let verifier_declare nom env =
  if not (chercher nom env) then
    raise (Erreur_portee ("Variable non declaree: " ^ nom))

(* Verification d'une expression *)
let rec verif_expr env = function
  | Cste _ -> ()
  | Ident nom -> verifier_declare nom env
  | Appel (nom, args) ->
      verifier_declare nom env;
      List.iter (verif_expr env) args
  | AccesTab (e1, e2) -> verif_expr env e1; verif_expr env e2
  | Taille _ -> ()
  | Deref e -> verif_expr env e
  | Adresse e -> verif_expr env e
  | Cast (_, e) -> verif_expr env e
  | Non e -> verif_expr env e
  | Binaire (_, e1, e2) -> verif_expr env e1; verif_expr env e2
  | Affectation (_, e1, e2) -> verif_expr env e1; verif_expr env e2

(* Verification d'une instruction *)
let rec verif_instr env = function
  | Expression e -> verif_expr env e
  | Vide -> ()
  | Bloc (decls, instrs) ->
      let env' = ouvrir_portee env in
      List.iter (fun d -> List.iter (fun n -> ajouter n env') d.noms) decls;
      List.iter (verif_instr env') instrs
  | Retour e -> verif_expr env e
  | Si (cond, alors, sinon) ->
      verif_expr env cond;
      verif_instr env alors;
      (match sinon with Some s -> verif_instr env s | None -> ())
  | TantQue (cond, corps) -> verif_expr env cond; verif_instr env corps
  | Faire (corps, cond) -> verif_instr env corps; verif_expr env cond
  | Pour (init, cond, incr, corps) ->
      (match init with Some e -> verif_expr env e | None -> ());
      (match cond with Some e -> verif_expr env e | None -> ());
      (match incr with Some e -> verif_expr env e | None -> ());
      verif_instr env corps

(* Verification d'une fonction *)
let verif_fonction env f =
  let env' = ouvrir_portee env in
  List.iter (fun p -> ajouter p.nom_param env') f.params;
  let (decls, instrs) = f.corps in
  List.iter (fun d -> List.iter (fun n -> ajouter n env') d.noms) decls;
  List.iter (verif_instr env') instrs

(* Verification du programme complet *)
let verifier prog =
  let env = ouvrir_portee (env_vide ()) in
  (* Premier passage: collecter les declarations globales *)
  List.iter (function
    | DeclGlobale d -> List.iter (fun n -> ajouter n env) d.noms
    | DefFonction f -> ajouter f.nom_fonc env
  ) prog;
  (* Deuxieme passage: verifier les corps des fonctions *)
  List.iter (function
    | DeclGlobale _ -> ()
    | DefFonction f -> verif_fonction env f
  ) prog;
  print_endline "Verification des portees: OK"
