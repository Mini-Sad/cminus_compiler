(* ast.ml - Abstract Syntax Tree definitions for C⁻ *)

(* Types in C⁻ *)
type base_type = 
  | Void
  | Char
  | Int
  | Float
  | Double

type type_modifier =
  | Signed
  | Unsigned
  | Short
  | Long

type ctype = {
  modifiers: type_modifier list;
  base: base_type;
  pointer_level: int;
}

(* Constants *)
type constant =
  | ConstInt of int
  | ConstFloat of float
  | ConstString of string

(* Binary operators *)
type binop = 
  | Add | Sub | Mul | Div | Mod
  | Lt | Gt | Le | Ge | Eq | Ne
  | And | Or

(* Assignment operators *)
type assignop =
  | Assign
  | AssignAdd
  | AssignSub
  | AssignMul
  | AssignDiv
  | AssignMod

(* Expressions *)
type expression =
  | Const of constant
  | Var of string
  | Call of string * expression list
  | ArrayAccess of expression * expression
  | Sizeof of ctype
  | Deref of expression
  | Address of expression
  | Cast of ctype * expression
  | Not of expression
  | BinOp of binop * expression * expression
  | Assign of assignop * expression * expression

(* Declarations *)
type declaration = {
  dtype: ctype;
  names: string list;
}

(* Statements *)
type statement =
  | Expr of expression
  | Empty
  | Block of declaration list * statement list
  | Return of expression
  | If of expression * statement * statement option
  | While of expression * statement
  | DoWhile of statement * expression
  | For of expression option * expression option * expression option * statement

(* Function parameters *)
type parameter = {
  ptype: ctype;
  pname: string;
}

(* Function definitions *)
type function_def = {
  return_type: ctype;
  fname: string;
  params: parameter list;
  body: declaration list * statement list;
}

(* Top-level declarations *)
type toplevel =
  | GlobalDecl of declaration
  | FunctionDef of function_def

(* A complete C⁻ file *)
type file = toplevel list