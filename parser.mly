/* parser.mly - Syntactic analyzer for C⁻ */

%{
  (* HEADER - OCaml code *)
  open Ast  (* We'll use our AST types *)
%}

/* ========== TOKEN DECLARATIONS ========== */

/* Keywords */
%token VOID CHAR INT FLOAT DOUBLE
%token SIGNED UNSIGNED SHORT LONG
%token IF ELSE WHILE DO FOR
%token RETURN SIZEOF

/* Identifiers and constants */
%token <string> IDENT
%token <int> INT_CONST
%token <float> FLOAT_CONST
%token <string> STRING_CONST

/* Operators */
%token PLUS MINUS STAR SLASH PERCENT
%token LT GT LE GE EQ NE
%token AND OR NOT
%token ASSIGN PLUS_ASSIGN MINUS_ASSIGN STAR_ASSIGN SLASH_ASSIGN PERCENT_ASSIGN
%token AMPERSAND

/* Punctuation */
%token LPAREN RPAREN
%token LBRACE RBRACE
%token LBRACKET RBRACKET
%token SEMICOLON COMMA

%token EOF

/* ========== PRECEDENCE AND ASSOCIATIVITY ========== */

/* Lower precedence = listed first */
/* Associativity: left = (a+b)+c, right = a+(b+c), nonassoc = no chaining */

%right ASSIGN PLUS_ASSIGN MINUS_ASSIGN STAR_ASSIGN SLASH_ASSIGN PERCENT_ASSIGN
%left OR
%left AND
%left EQ NE
%left LT GT LE GE
%left PLUS MINUS
%left STAR SLASH PERCENT
%right NOT CAST DEREF ADDR  /* unary operators */
%left LBRACKET  /* array access */

/* Fake precedence for dangling else */
%nonassoc LOWER_THAN_ELSE
%nonassoc ELSE

/* ========== START SYMBOL ========== */

// %start <Ast.file> file
%start file
%type <Ast.file> file

%%

/* ========== GRAMMAR RULES ========== */


/* ===== TOP LEVEL: FILE ===== */

file:
  | toplevel_list EOF  { $1 }
  ;

toplevel_list:
  | /* empty */              { [] }
  | toplevel toplevel_list   { $1 :: $2 }
  ;

toplevel:
  | declaration  { GlobalDecl $1 }
  | function_def { FunctionDef $1 }
  ;

/* ===== TYPES ===== */

base_type:
  | VOID   { Void }
  | CHAR   { Char }
  | INT    { Int }
  | FLOAT  { Float }
  | DOUBLE { Double }
  ;

type_modifier:
  | SIGNED   { Signed }
  | UNSIGNED { Unsigned }
  | SHORT    { Short }
  | LONG     { Long }
  ;

modifier_list:
  | /* empty */                    { [] }
  | type_modifier modifier_list    { $1 :: $2 }
  ;

star_list:
  | /* empty */         { [] }
  | STAR star_list      { () :: $2 }
  ;

ctype:
  | modifier_list base_type star_list
      { { modifiers = $1; base = $2; pointer_level = List.length $3 } }
  ;

/* ===== DECLARATIONS ===== */

declaration:
  | ctype ident_list SEMICOLON
      { { dtype = $1; names = $2 } }
  ;

ident_list:
  | IDENT                    { [$1] }
  | IDENT COMMA ident_list   { $1 :: $3 }
  ;

/* ===== FUNCTION DEFINITIONS ===== */

function_def:
  | ctype IDENT LPAREN parameter_list RPAREN block
      { { return_type = $1; fname = $2; params = $4; body = $6 } }
  ;

parameter_list:
  | /* empty */                     { [] }
  | parameter_nonempty_list         { $1 }
  ;

parameter_nonempty_list:
  | parameter                                { [$1] }
  | parameter COMMA parameter_nonempty_list  { $1 :: $3 }
  ;

parameter:
  | ctype IDENT  { { ptype = $1; pname = $2 } }
  ;

block:
  | LBRACE declaration_list statement_list RBRACE
      { ($2, $3) }
  ;

declaration_list:
  | /* empty */                       { [] }
  | declaration declaration_list      { $1 :: $2 }
  ;

statement_list:
  | /* empty */                  { [] }
  | statement statement_list     { $1 :: $2 }
  ;

/* ===== STATEMENTS ===== */

statement:
  | expression SEMICOLON
      { Expr $1 }
  
  | SEMICOLON
      { Empty }
  
  | LBRACE declaration_list statement_list RBRACE 
      { Block ($2, $3) }
  
  | RETURN expression SEMICOLON
      { Return $2 }
  
  | IF LPAREN expression RPAREN statement ELSE statement
      { If ($3, $5, Some $7) }
  
  | IF LPAREN expression RPAREN statement  %prec LOWER_THAN_ELSE
      { If ($3, $5, None) }
  
  | WHILE LPAREN expression RPAREN statement
      { While ($3, $5) }
  
  | DO statement WHILE LPAREN expression RPAREN SEMICOLON
      { DoWhile ($2, $5) }
  
  | FOR LPAREN opt_expression SEMICOLON opt_expression SEMICOLON opt_expression RPAREN statement
      { For ($3, $5, $7, $9) }
  ;

opt_expression:
  | /* empty */   { None }
  | expression    { Some $1 }
  ;

// /* Fake precedence for dangling else */
// %nonassoc LOWER_THAN_ELSE
// %nonassoc ELSE

/* ===== EXPRESSIONS ===== */

expression:
  /* Constants */
  | INT_CONST    { Const (ConstInt $1) }
  | FLOAT_CONST  { Const (ConstFloat $1) }
  | STRING_CONST { Const (ConstString $1) }
  
  /* Variable */
  | IDENT        { Var $1 }
  
  /* Function call */
  | IDENT LPAREN expression_list RPAREN
      { Call ($1, $3) }
  
  /* Array access */
  | expression LBRACKET expression RBRACKET
      { ArrayAccess ($1, $3) }
  
  /* Sizeof */
  | SIZEOF LPAREN ctype RPAREN
      { Sizeof $3 }
  
  /* Dereference */
  | STAR expression  %prec DEREF
      { Deref $2 }
  
  /* Address */
  | AMPERSAND expression  %prec ADDR
      { Address $2 }
  
  /* Cast */
  | LPAREN ctype RPAREN expression  %prec CAST
      { Cast ($2, $4) }
  
  /* Negation */
  | NOT expression
      { Not $2 }
  
  /* Binary operations */
  | expression PLUS expression    { BinOp (Add, $1, $3) }
  | expression MINUS expression   { BinOp (Sub, $1, $3) }
  | expression STAR expression    { BinOp (Mul, $1, $3) }
  | expression SLASH expression   { BinOp (Div, $1, $3) }
  | expression PERCENT expression { BinOp (Mod, $1, $3) }
  
  /* Comparisons */
  | expression LT expression { BinOp (Lt, $1, $3) }
  | expression GT expression { BinOp (Gt, $1, $3) }
  | expression LE expression { BinOp (Le, $1, $3) }
  | expression GE expression { BinOp (Ge, $1, $3) }
  | expression EQ expression { BinOp (Eq, $1, $3) }
  | expression NE expression { BinOp (Ne, $1, $3) }
  
  /* Logical */
  | expression AND expression { BinOp (And, $1, $3) }
  | expression OR expression  { BinOp (Or, $1, $3) }
  
  /* Assignments */
  | expression ASSIGN expression        { Assign (Assign, $1, $3) }
  | expression PLUS_ASSIGN expression   { Assign (AssignAdd, $1, $3) }
  | expression MINUS_ASSIGN expression  { Assign (AssignSub, $1, $3) }
  | expression STAR_ASSIGN expression   { Assign (AssignMul, $1, $3) }
  | expression SLASH_ASSIGN expression  { Assign (AssignDiv, $1, $3) }
  | expression PERCENT_ASSIGN expression { Assign (AssignMod, $1, $3) }
  
  /* Parentheses */
  | LPAREN expression RPAREN  { $2 }
  ;

expression_list:
  | /* empty */                       { [] }
  | expression_nonempty_list          { $1 }
  ;

expression_nonempty_list:
  | expression                                 { [$1] }
  | expression COMMA expression_nonempty_list  { $1 :: $3 }
  ;