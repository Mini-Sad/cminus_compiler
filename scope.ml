(* scope.ml - Scope checking for C⁻ *)

open Ast

(* Exception for scope errors *)
exception Scope_error of string

let error msg = raise (Scope_error msg)

(* Symbol table: maps identifier names to their info *)
(* We'll keep it simple: just track if something is declared *)
type symbol_info = 
  | VarSymbol of ctype
  | FuncSymbol of ctype * parameter list

(* Environment: a stack of scopes *)
(* Each scope is a hash table mapping names to symbol_info *)
type env = (string, symbol_info) Hashtbl.t list

(* Create a new empty environment *)
let empty_env () : env = []

(* Add a new scope level *)
let push_scope (env : env) : env =
  Hashtbl.create 20 :: env

(* Remove the innermost scope *)
let pop_scope (env : env) : env =
  match env with
  | [] -> error "Internal error: popping empty environment"
  | _ :: rest -> rest

(* Look up a symbol in the environment (search all scopes) *)
let rec lookup (name : string) (env : env) : symbol_info option =
  match env with
  | [] -> None
  | scope :: rest ->
      try Some (Hashtbl.find scope name)
      with Not_found -> lookup name rest

(* Add a symbol to the current (innermost) scope *)
let add_symbol (name : string) (info : symbol_info) (env : env) : unit =
  match env with
  | [] -> error "Internal error: adding to empty environment"
  | scope :: _ ->
      if Hashtbl.mem scope name then
        error (Printf.sprintf "Variable '%s' already declared in this scope" name)
      else
        Hashtbl.add scope name info

(* Check if a symbol exists (and error if not) *)
let check_declared (name : string) (env : env) : unit =
  match lookup name env with
  | Some _ -> ()
  | None -> error (Printf.sprintf "Variable '%s' not declared" name)

(* ========== CHECKING FUNCTIONS ========== *)

(* Check an expression *)
let rec check_expression (expr : expression) (env : env) : unit =
  match expr with
  | Const _ -> ()  (* Constants are always valid *)
  
  | Var name ->
      check_declared name env
  
  | Call (fname, args) ->
      (* Check that function is declared *)
      check_declared fname env;
      (* Check all argument expressions *)
      List.iter (fun e -> check_expression e env) args
  
  | ArrayAccess (arr, idx) ->
      check_expression arr env;
      check_expression idx env
  
  | Sizeof _ -> ()  (* sizeof(type) doesn't reference variables *)
  
  | Deref e ->
      check_expression e env
  
  | Address e ->
      check_expression e env
  
  | Cast (_, e) ->
      check_expression e env
  
  | Not e ->
      check_expression e env
  
  | BinOp (_, e1, e2) ->
      check_expression e1 env;
      check_expression e2 env
  
  | Assign (_, e1, e2) ->
      check_expression e1 env;
      check_expression e2 env

(* Check a statement *)
let rec check_statement (stmt : statement) (env : env) : unit =
  match stmt with
  | Expr e ->
      check_expression e env
  
  | Empty -> ()
  
  | Block (decls, stmts) ->
      (* Create a new scope for this block *)
      let env' = push_scope env in
      
      (* Add all declarations to the new scope *)
      List.iter (fun decl ->
        List.iter (fun name ->
          add_symbol name (VarSymbol decl.dtype) env'
        ) decl.names
      ) decls;
      
      (* Check all statements in the new scope *)
      List.iter (fun s -> check_statement s env') stmts
      (* Scope is automatically popped when we exit *)
  
  | Return e ->
      check_expression e env
  
  | If (cond, then_stmt, else_stmt_opt) ->
      check_expression cond env;
      check_statement then_stmt env;
      (match else_stmt_opt with
       | Some else_stmt -> check_statement else_stmt env
       | None -> ())
  
  | While (cond, body) ->
      check_expression cond env;
      check_statement body env
  
  | DoWhile (body, cond) ->
      check_statement body env;
      check_expression cond env
  
  | For (init_opt, cond_opt, incr_opt, body) ->
      (* Check all optional expressions *)
      (match init_opt with Some e -> check_expression e env | None -> ());
      (match cond_opt with Some e -> check_expression e env | None -> ());
      (match incr_opt with Some e -> check_expression e env | None -> ());
      check_statement body env

(* Check a function definition *)
let check_function (func : function_def) (env : env) : unit =
  (* Create a new scope for the function body *)
  let env' = push_scope env in
  
  (* Add parameters to the function scope *)
  List.iter (fun param ->
    add_symbol param.pname (VarSymbol param.ptype) env'
  ) func.params;
  
  (* Check the function body *)
  let (decls, stmts) = func.body in
  
  (* Add local declarations *)
  List.iter (fun decl ->
    List.iter (fun name ->
      add_symbol name (VarSymbol decl.dtype) env'
    ) decl.names
  ) decls;
  
  (* Check all statements *)
  List.iter (fun s -> check_statement s env') stmts

(* Check an entire file *)
let check_scope (prog : file) : unit =
  (* Start with global scope *)
  let env = push_scope (empty_env ()) in
  
  (* First pass: collect all global declarations and function names *)
  List.iter (fun toplevel ->
    match toplevel with
    | GlobalDecl decl ->
        List.iter (fun name ->
          add_symbol name (VarSymbol decl.dtype) env
        ) decl.names
    
    | FunctionDef func ->
        (* Add function to global scope *)
        add_symbol func.fname (FuncSymbol (func.return_type, func.params)) env
  ) prog;
  
  (* Second pass: check function bodies *)
  List.iter (fun toplevel ->
    match toplevel with
    | GlobalDecl _ -> ()  (* Already handled *)
    | FunctionDef func -> check_function func env
  ) prog;
  
  Printf.printf "✅ Scope check passed!\n"