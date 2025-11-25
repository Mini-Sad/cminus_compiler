(* typecheck.ml - Type checking for C⁻ *)

open Ast

(* Exception for type errors *)
exception Type_error of string

let error msg = raise (Type_error msg)

(* Simplified type system - only 3 base types *)
type simple_type =
  | SInt      (* All integer types *)
  | SFloat    (* All floating-point types *)
  | SVoid
  | SPointer of simple_type  (* Pointer to a type *)

(* Convert a ctype to simplified type *)
let rec simplify_type (t : ctype) : simple_type =
  (* Check if it's a pointer *)
  if t.pointer_level > 0 then
    (* Get the base type without pointer *)
    let base_t = { t with pointer_level = t.pointer_level - 1 } in
    SPointer (simplify_type base_t)
  else
    (* Not a pointer - simplify base type *)
    match t.base with
    | Void -> SVoid
    | Char | Int -> SInt  (* char is treated as int *)
    | Float | Double -> SFloat  (* double is treated as float *)

(* Pretty print a simple type *)
let rec string_of_type = function
  | SInt -> "int"
  | SFloat -> "float"
  | SVoid -> "void"
  | SPointer t -> string_of_type t ^ "*"

(* Check if two types are equal *)
let rec types_equal t1 t2 =
  match t1, t2 with
  | SInt, SInt -> true
  | SFloat, SFloat -> true
  | SVoid, SVoid -> true
  | SPointer t1', SPointer t2' -> types_equal t1' t2'
  | _, _ -> false

(* ========== SYMBOL TABLE (with type info) ========== *)

type symbol_info = 
  | VarSymbol of simple_type
  | FuncSymbol of simple_type * (simple_type * string) list  (* return type, params *)

type env = (string, symbol_info) Hashtbl.t list

let empty_env () : env = []

let push_scope (env : env) : env =
  Hashtbl.create 20 :: env

let pop_scope (env : env) : env =
  match env with
  | [] -> error "Internal error: popping empty environment"
  | _ :: rest -> rest

let rec lookup (name : string) (env : env) : symbol_info option =
  match env with
  | [] -> None
  | scope :: rest ->
      try Some (Hashtbl.find scope name)
      with Not_found -> lookup name rest

let add_symbol (name : string) (info : symbol_info) (env : env) : unit =
  match env with
  | [] -> error "Internal error: adding to empty environment"
  | scope :: _ ->
      if Hashtbl.mem scope name then
        error (Printf.sprintf "Variable '%s' already declared in this scope" name)
      else
        Hashtbl.add scope name info

(* ========== TYPE CHECKING FUNCTIONS ========== *)

(* Check an expression and return its type *)
let rec check_expression (expr : expression) (env : env) : simple_type =
  match expr with
  
  | Const c ->
      (match c with
       | ConstInt _ -> SInt
       | ConstFloat _ -> SFloat
       | ConstString _ -> SPointer SInt  (* string is char* which is int* *)
      )
  
  | Var name ->
      (match lookup name env with
       | Some (VarSymbol t) -> t
       | Some (FuncSymbol _) -> 
           error (Printf.sprintf "'%s' is a function, not a variable" name)
       | None -> 
           error (Printf.sprintf "Variable '%s' not declared" name)
      )
  
  | Call (fname, args) ->
      (match lookup fname env with
       | Some (FuncSymbol (ret_type, params)) ->
           (* Check number of arguments *)
           if List.length args <> List.length params then
             error (Printf.sprintf "Function '%s' expects %d arguments, got %d"
                     fname (List.length params) (List.length args));
           
           (* Check each argument type *)
           List.iter2 (fun arg (param_type, _) ->
             let arg_type = check_expression arg env in
             if not (types_equal arg_type param_type) then
               error (Printf.sprintf "Argument type mismatch: expected %s, got %s"
                       (string_of_type param_type) (string_of_type arg_type))
           ) args params;
           
           ret_type
       
       | Some (VarSymbol _) ->
           error (Printf.sprintf "'%s' is a variable, not a function" fname)
       | None ->
           error (Printf.sprintf "Function '%s' not declared" fname)
      )
  
  | ArrayAccess (arr, idx) ->
      let arr_type = check_expression arr env in
      let idx_type = check_expression idx env in
      
      (* Index must be integer *)
      if not (types_equal idx_type SInt) then
        error (Printf.sprintf "Array index must be int, got %s" 
                (string_of_type idx_type));
      
      (* Array must be pointer *)
      (match arr_type with
       | SPointer elem_type -> elem_type
       | _ -> error (Printf.sprintf "Cannot index non-pointer type %s" 
                      (string_of_type arr_type))
      )
  
  | Sizeof _ -> SInt  (* sizeof always returns int *)
  
  | Deref e ->
      let e_type = check_expression e env in
      (match e_type with
       | SPointer t -> t
       | _ -> error (Printf.sprintf "Cannot dereference non-pointer type %s"
                      (string_of_type e_type))
      )
  
  | Address e ->
      let e_type = check_expression e env in
      SPointer e_type
  
  | Cast (target_type, e) ->
      (* Just check that the expression is valid, then return target type *)
      let _ = check_expression e env in
      simplify_type target_type
  
  | Not e ->
      let e_type = check_expression e env in
      if not (types_equal e_type SInt) then
        error (Printf.sprintf "Logical NOT requires int, got %s" 
                (string_of_type e_type));
      SInt
  
  | BinOp (op, e1, e2) ->
      let t1 = check_expression e1 env in
      let t2 = check_expression e2 env in
      
      (match op with
       | Add | Sub | Mul | Div ->
           (* Arithmetic: both sides must have same type (int or float) *)
           if not (types_equal t1 t2) then
             error (Printf.sprintf "Type mismatch in arithmetic: %s and %s"
                     (string_of_type t1) (string_of_type t2));
           
           if types_equal t1 SInt || types_equal t1 SFloat then
             t1  (* Result has same type as operands *)
           else
             error (Printf.sprintf "Arithmetic operations require int or float, got %s"
                     (string_of_type t1))
       
       | Mod ->
           (* Modulo: both sides must be int *)
           if not (types_equal t1 SInt && types_equal t2 SInt) then
             error "Modulo operation requires int operands";
           SInt
       
       | Lt | Gt | Le | Ge | Eq | Ne ->
           (* Comparison: both sides must have same type *)
           if not (types_equal t1 t2) then
             error (Printf.sprintf "Type mismatch in comparison: %s and %s"
                     (string_of_type t1) (string_of_type t2));
           SInt  (* Comparisons return int (boolean) *)
       
       | And | Or ->
           (* Logical: both sides must be int *)
           if not (types_equal t1 SInt && types_equal t2 SInt) then
             error "Logical operations require int operands";
           SInt
      )
  
  | Assign (op, e1, e2) ->
      let t1 = check_expression e1 env in
      let t2 = check_expression e2 env in
      
      (* Both sides must have same type *)
      if not (types_equal t1 t2) then
        error (Printf.sprintf "Type mismatch in assignment: %s = %s"
                (string_of_type t1) (string_of_type t2));
      
      (* For compound assignments (+=, -=, etc.), check operation is valid *)
      (match op with
       | Assign -> ()  (* Simple assignment is always OK *)
       | AssignAdd | AssignSub | AssignMul | AssignDiv ->
           if not (types_equal t1 SInt || types_equal t1 SFloat) then
             error (Printf.sprintf "Compound assignment requires int or float, got %s"
                     (string_of_type t1))
       | AssignMod ->
           if not (types_equal t1 SInt) then
             error "Modulo assignment requires int operands"
      );
      
      t1  (* Assignment returns the type of the assigned value *)

(* Check a statement (statements don't return types) *)
let rec check_statement (stmt : statement) (env : env) (return_type : simple_type) : unit =
  match stmt with
  | Expr e ->
      let _ = check_expression e env in
      ()
  
  | Empty -> ()
  
  | Block (decls, stmts) ->
      (* Create new scope *)
      let env' = push_scope env in
      
      (* Add declarations *)
      List.iter (fun decl ->
        let simple_t = simplify_type decl.dtype in
        List.iter (fun name ->
          add_symbol name (VarSymbol simple_t) env'
        ) decl.names
      ) decls;
      
      (* Check statements *)
      List.iter (fun s -> check_statement s env' return_type) stmts
  
  | Return e ->
      let e_type = check_expression e env in
      if not (types_equal e_type return_type) then
        error (Printf.sprintf "Return type mismatch: expected %s, got %s"
                (string_of_type return_type) (string_of_type e_type))
  
  | If (cond, then_stmt, else_stmt_opt) ->
      let cond_type = check_expression cond env in
      if not (types_equal cond_type SInt) then
        error (Printf.sprintf "If condition must be int, got %s" 
                (string_of_type cond_type));
      
      check_statement then_stmt env return_type;
      (match else_stmt_opt with
       | Some else_stmt -> check_statement else_stmt env return_type
       | None -> ())
  
  | While (cond, body) ->
      let cond_type = check_expression cond env in
      if not (types_equal cond_type SInt) then
        error (Printf.sprintf "While condition must be int, got %s" 
                (string_of_type cond_type));
      
      check_statement body env return_type
  
  | DoWhile (body, cond) ->
      check_statement body env return_type;
      let cond_type = check_expression cond env in
      if not (types_equal cond_type SInt) then
        error (Printf.sprintf "Do-while condition must be int, got %s" 
                (string_of_type cond_type))
  
  | For (init_opt, cond_opt, incr_opt, body) ->
      (match init_opt with 
       | Some e -> let _ = check_expression e env in ()
       | None -> ());
      
      (match cond_opt with 
       | Some e -> 
           let t = check_expression e env in
           if not (types_equal t SInt) then
             error (Printf.sprintf "For condition must be int, got %s" 
                     (string_of_type t))
       | None -> ());
      
      (match incr_opt with 
       | Some e -> let _ = check_expression e env in ()
       | None -> ());
      
      check_statement body env return_type

(* Check a function definition *)
let check_function (func : function_def) (env : env) : unit =
  let return_type = simplify_type func.return_type in
  
  (* Create new scope for function *)
  let env' = push_scope env in
  
  (* Add parameters *)
  List.iter (fun param ->
    let param_type = simplify_type param.ptype in
    add_symbol param.pname (VarSymbol param_type) env'
  ) func.params;
  
  (* Add local declarations *)
  let (decls, stmts) = func.body in
  List.iter (fun decl ->
    let simple_t = simplify_type decl.dtype in
    List.iter (fun name ->
      add_symbol name (VarSymbol simple_t) env'
    ) decl.names
  ) decls;
  
  (* Check statements with return type *)
  List.iter (fun s -> check_statement s env' return_type) stmts

(* Check an entire file *)
let check_types (prog : file) : unit =
  (* Create global scope *)
  let env = push_scope (empty_env ()) in
  
  (* First pass: collect all declarations *)
  List.iter (fun toplevel ->
    match toplevel with
    | GlobalDecl decl ->
        let simple_t = simplify_type decl.dtype in
        List.iter (fun name ->
          add_symbol name (VarSymbol simple_t) env
        ) decl.names
    
    | FunctionDef func ->
        let ret_type = simplify_type func.return_type in
        let params = List.map (fun p -> 
          (simplify_type p.ptype, p.pname)
        ) func.params in
        add_symbol func.fname (FuncSymbol (ret_type, params)) env
  ) prog;
  
  (* Second pass: check function bodies *)
  List.iter (fun toplevel ->
    match toplevel with
    | GlobalDecl _ -> ()
    | FunctionDef func -> check_function func env
  ) prog;
  
  Printf.printf "✅ Type check passed!\n"