{
  open Parser
}

(* Expressions regulieres *)
let lettre = ['a'-'z' 'A'-'Z']
let chiffre = ['0'-'9']
let ident = (lettre | '_') (lettre | chiffre | '_')*
let decimal = ['1'-'9'] chiffre*
let octal = '0' ['0'-'7']*
let hexa = '0' ['x' 'X'] ['0'-'9' 'a'-'f' 'A'-'F']+
let exposant = ['e' 'E'] ['+' '-']? chiffre+
(*let flottant = chiffre+ '.' chiffre* exposant? | chiffre* '.' chiffre+ exposant? | chiffre+ exposant
*)
let flottant = ['-' '+']? (chiffre+ '.' chiffre* exposant? | chiffre* '.' chiffre+ exposant? | chiffre+ exposant)
rule token = parse
  (* Espaces et commentaires *)
  | [' ' '\t' '\r']+ { token lexbuf }
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | "//" [^ '\n']* { token lexbuf }
  | "/*" ([^ '*'] | '*' [^ '/'])* "*/" { token lexbuf }
  | '#' [^ '\n']* { token lexbuf }
  (* Mots cles - types *)
  | "void" { VOID }
  | "char" { CHAR }
  | "int" { INT }
  | "float" { FLOAT }
  | "double" { DOUBLE }
  | "signed" { SIGNED }
  | "unsigned" { UNSIGNED }
  | "short" { SHORT }
  | "long" { LONG }
  (* Mots cles - controle *)
  | "if" { IF }
  | "else" { ELSE }
  | "while" { WHILE }
  | "do" { DO }
  | "for" { FOR }
  | "return" { RETURN }
  | "sizeof" { SIZEOF }
  (* Identificateurs *)
  | ident as s { IDENT s }
  (* Constantes *)
  | decimal as n { CSTE_ENT (int_of_string n) }
  | octal as n { CSTE_ENT (int_of_string n) }
  | hexa as n { CSTE_ENT (int_of_string n) }
  | flottant as f { CSTE_FLOT (float_of_string f) }
  | '"' [^ '"' '\n']* '"' as s { CSTE_CHAINE (String.sub s 1 (String.length s - 2)) }
  (* Operateurs *)
  | "+=" { PLUS_EQ }
  | "-=" { MOINS_EQ }
  | "*=" { MULT_EQ }
  | "/=" { DIV_EQ }
  | "%=" { MOD_EQ }
  | "==" { EGAL_EGAL }
  | "!=" { DIFF }
  | "<=" { INF_EQ }
  | ">=" { SUP_EQ }
  | "&&" { ET }
  | "||" { OU }
  | '+' { PLUS }
  | '-' { MOINS }
  | '*' { MULT }
  | '/' { DIV }
  | '%' { MOD }
  | '<' { INF }
  | '>' { SUP }
  | '!' { NON }
  | '=' { EGAL }
  | '&' { ADRESSE }
  (* Ponctuation *)
  | '(' { PARG }
  | ')' { PARD }
  | '{' { ACCG }
  | '}' { ACCD }
  | '[' { CROG }
  | ']' { CROD }
  | ';' { PTVIRG }
  | ',' { VIRG }
  (* Fin de fichier *)
  | eof { EOF }
  (* Erreur *)
  | _ as c { failwith ("Erreur lexicale: " ^ String.make 1 c) }
