(* ast.ml - Arbre de syntaxe abstraite pour C- *)

(* Types de base *)
type type_base = 
  | Void | Char | Int | Float | Double

(* Modificateurs de type *)
type modificateur = Signed | Unsigned | Short | Long

(* Type complet *)
type ctype = {
  modifs: modificateur list;
  base: type_base;
  pointeur: int;   (* niveau de pointeur: 0 = pas pointeur, 1 = *, 2 = ** etc *)
}

(* Constantes *)
type constante =
  | CsteEntiere of int
  | CsteFlottante of float
  | CsteChaine of string

(* Operateurs binaires *)
type op_binaire = 
  | Plus | Moins | Mult | Div | Mod
  | Inf | Sup | InfEq | SupEq | Egal | Diff
  | Et | Ou

(* Operateurs d'affectation *)
type op_affectation = Affect | AffectPlus | AffectMoins | AffectMult | AffectDiv | AffectMod

(* Expressions *)
type expr =
  | Cste of constante
  | Ident of string
  | Appel of string * expr list
  | AccesTab of expr * expr
  | Taille of ctype
  | Deref of expr
  | Adresse of expr
  | Cast of ctype * expr
  | Non of expr
  | Binaire of op_binaire * expr * expr
  | Affectation of op_affectation * expr * expr

(* Declaration de variable *)
type declaration = { typ: ctype; noms: string list; }

(* Instructions *)
type instr =
  | Expression of expr
  | Vide
  | Bloc of declaration list * instr list
  | Retour of expr
  | Si of expr * instr * instr option
  | TantQue of expr * instr
  | Faire of instr * expr
  | Pour of expr option * expr option * expr option * instr

(* Parametre de fonction *)
type parametre = { type_param: ctype; nom_param: string; }

(* Definition de fonction *)
type fonction = {
  type_retour: ctype;
  nom_fonc: string;
  params: parametre list;
  corps: declaration list * instr list;
}

(* Declaration globale *)
type global =
  | DeclGlobale of declaration
  | DefFonction of fonction

(* Programme complet *)
type programme = global list
