(* Définition des types *)
type types_aux =
| Void
| Char 
| Int 
| Float 
| Double
;;

type attribut = 
| Signed
| Unsigned
| Short
| Long
;;

type types = 
  attribut list * types_aux * int  (* int pour le nombre de '*' *)
;;

(* Type des constantes *)
type constante =
| Decimal of int 
| Float of float
| String of string
;;

(* Type des identifiants *)
type identifier = string
;;

(* Type des expressions *)
type operation = 
| Plus
| Minus
| Divide
| Times 
| Percent
| MoreThan 
| LessThan
| MoreOrEqual
| LessOrEqual
| Equal
| NotEqual
| And
| Or
;;

type expression = 
| Id of identifier
| Const of constante
| Call of identifier * expression list 
| ArrayCall of expression * expression
| SizeOf of types 
| Dereferencement of expression
| Adress of expression 
| Convertion of types * expression
| Negation of expression
| Operation of expression * operation * expression
| Parenthese of expression
;;

(* Type des déclarations *)
type declaration = 
| Variable of types * identifier list
| Function of types * identifier * (types * identifier) list option * instruction. (* instruction est ici pour son type Bloc *)
;;

(* Type des instructions *)
type instruction =
| Expression of expression
| Dot
| Bloc of declaration list * instruction list
| Return of expression
| Condition of expression * instruction * instruction option 
| While of expression * instruction
| For of expression option * expression option * expression option * instruction
;;

(* Type de fichier *)
type file = 
  declaration list
;;