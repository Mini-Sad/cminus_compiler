%{
  open Ast
%}

/* Tokens - mots cles */
%token VOID CHAR INT FLOAT DOUBLE
%token SIGNED UNSIGNED SHORT LONG
%token IF ELSE WHILE DO FOR RETURN SIZEOF

/* Tokens - identificateurs et constantes */
%token<string> IDENT
%token<int> CSTE_ENT
%token<float> CSTE_FLOT
%token<string> CSTE_CHAINE

/* Tokens - operateurs */
%token PLUS MOINS MULT DIV MOD
%token INF SUP INF_EQ SUP_EQ EGAL_EGAL DIFF
%token ET OU NON
%token EGAL PLUS_EQ MOINS_EQ MULT_EQ DIV_EQ MOD_EQ
%token ADRESSE

/* Tokens - ponctuation */
%token PARG PARD ACCG ACCD CROG CROD PTVIRG VIRG
%token EOF

/* Priorites (du plus faible au plus fort) */
%right EGAL PLUS_EQ MOINS_EQ MULT_EQ DIV_EQ MOD_EQ
%left OU
%left ET
%left EGAL_EGAL DIFF
%left INF SUP INF_EQ SUP_EQ
%left PLUS MOINS
%left MULT DIV MOD
%right NON DEREF ADDR CAST
%left CROG

%nonassoc SINON
%nonassoc ELSE

/* Point d'entree */
%start prog
%type<Ast.programme> prog

%%

/* Programme */
prog: liste_decl EOF { $1 }

liste_decl:
  | { [] }
  | decl_globale liste_decl { $1 :: $2 }

decl_globale:
  | declaration { DeclGlobale $1 }
  | fonction { DefFonction $1 }

/* Types */
type_base:
  | VOID { Void }
  | CHAR { Char }
  | INT { Int }
  | FLOAT { Float }
  | DOUBLE { Double }

modificateur:
  | SIGNED { Signed }
  | UNSIGNED { Unsigned }
  | SHORT { Short }
  | LONG { Long }

liste_modif:
  | { [] }
  | modificateur liste_modif { $1 :: $2 }

liste_etoile:
  | { [] }
  | MULT liste_etoile { () :: $2 }

ctype: liste_modif type_base liste_etoile
  { { modifs = $1; base = $2; pointeur = List.length $3 } }

/* Declarations */
declaration: ctype liste_ident PTVIRG
  { { typ = $1; noms = $2 } }

liste_ident:
  | IDENT { [$1] }
  | IDENT VIRG liste_ident { $1 :: $3 }

/* Fonctions */
fonction: ctype IDENT PARG liste_params PARD bloc
  { { type_retour = $1; nom_fonc = $2; params = $4; corps = $6 } }

liste_params:
  | { [] }
  | params_non_vide { $1 }

params_non_vide:
  | param { [$1] }
  | param VIRG params_non_vide { $1 :: $3 }

param: ctype IDENT
  { { type_param = $1; nom_param = $2 } }

bloc: ACCG liste_decl_loc liste_instr ACCD
  { ($2, $3) }

liste_decl_loc:
  | { [] }
  | declaration liste_decl_loc { $1 :: $2 }

liste_instr:
  | { [] }
  | instr liste_instr { $1 :: $2 }

/* Instructions */
instr:
  | expr PTVIRG { Expression $1 }
  | PTVIRG { Vide }
  | ACCG liste_decl_loc liste_instr ACCD { Bloc ($2, $3) }
  | RETURN expr PTVIRG { Retour $2 }
  | IF PARG expr PARD instr ELSE instr { Si ($3, $5, Some $7) }
  | IF PARG expr PARD instr %prec SINON { Si ($3, $5, None) }
  | WHILE PARG expr PARD instr { TantQue ($3, $5) }
  | DO instr WHILE PARG expr PARD PTVIRG { Faire ($2, $5) }
  | FOR PARG expr_opt PTVIRG expr_opt PTVIRG expr_opt PARD instr { Pour ($3, $5, $7, $9) }

expr_opt:
  | { None }
  | expr { Some $1 }

/* Expressions */
expr:
  | CSTE_ENT { Cste (CsteEntiere $1) }
  | CSTE_FLOT { Cste (CsteFlottante $1) }
  | CSTE_CHAINE { Cste (CsteChaine $1) }
  | CSTE_CHAINE CSTE_CHAINE { Cste (CsteChaine ($1 ^ $2)) }
  | CSTE_CHAINE CSTE_CHAINE CSTE_CHAINE { Cste (CsteChaine ($1 ^ $2 ^ $3)) }
  | IDENT { Ident $1 }
  | IDENT PARG liste_expr PARD { Appel ($1, $3) }
  | expr CROG expr CROD { AccesTab ($1, $3) }
  | SIZEOF PARG ctype PARD { Taille $3 }
  | MULT expr %prec DEREF { Deref $2 }
  | ADRESSE expr %prec ADDR { Adresse $2 }
  | PARG ctype PARD expr %prec CAST { Cast ($2, $4) }
  | NON expr { Non $2 }
  | MOINS expr %prec NON { Binaire (Moins, Cste (CsteEntiere 0), $2) }
  | PLUS expr %prec NON { $2 }
  | expr PLUS expr { Binaire (Plus, $1, $3) }
  | expr MOINS expr { Binaire (Moins, $1, $3) }
  | expr MULT expr { Binaire (Mult, $1, $3) }
  | expr DIV expr { Binaire (Div, $1, $3) }
  | expr MOD expr { Binaire (Mod, $1, $3) }
  | expr INF expr { Binaire (Inf, $1, $3) }
  | expr SUP expr { Binaire (Sup, $1, $3) }
  | expr INF_EQ expr { Binaire (InfEq, $1, $3) }
  | expr SUP_EQ expr { Binaire (SupEq, $1, $3) }
  | expr EGAL_EGAL expr { Binaire (Egal, $1, $3) }
  | expr DIFF expr { Binaire (Diff, $1, $3) }
  | expr ET expr { Binaire (Et, $1, $3) }
  | expr OU expr { Binaire (Ou, $1, $3) }
  | expr EGAL expr { Affectation (Affect, $1, $3) }
  | expr PLUS_EQ expr { Affectation (AffectPlus, $1, $3) }
  | expr MOINS_EQ expr { Affectation (AffectMoins, $1, $3) }
  | expr MULT_EQ expr { Affectation (AffectMult, $1, $3) }
  | expr DIV_EQ expr { Affectation (AffectDiv, $1, $3) }
  | expr MOD_EQ expr { Affectation (AffectMod, $1, $3) }
  | PARG expr PARD { $2 }

liste_expr:
  | { [] }
  | expr_non_vide { $1 }

expr_non_vide:
  | expr { [$1] }
  | expr VIRG expr_non_vide { $1 :: $3 }
