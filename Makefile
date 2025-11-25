# Makefile for C⁻ compiler

OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc

all: cminus

# Generate parser
parser.ml parser.mli: parser.mly ast.cmo
	$(OCAMLYACC) parser.mly

# Generate lexer
lexer.ml: lexer.mll parser.cmi
	$(OCAMLLEX) lexer.mll

# Compile AST
ast.cmo: ast.ml
	$(OCAMLC) -c ast.ml

# Compile parser interface
parser.cmi: parser.mli ast.cmo
	$(OCAMLC) -c parser.mli

# Compile parser implementation
parser.cmo: parser.ml parser.cmi
	$(OCAMLC) -c parser.ml

# Compile lexer
lexer.cmo: lexer.ml parser.cmi
	$(OCAMLC) -c lexer.ml

# Compile scope checker
scope.cmo: scope.ml ast.cmo
	$(OCAMLC) -c scope.ml

# Compile test_lexer
test_lexer: ast.cmo parser.cmo lexer.cmo test_lexer.ml
	$(OCAMLC) -o test_lexer ast.cmo parser.cmo lexer.cmo test_lexer.ml

# # Compile test_lexer
# test_lexer: tokens.cmo lexer.cmo test_lexer.ml
# 	$(OCAMLC) -o test_lexer tokens.cmo lexer.cmo test_lexer.ml

# Compile type checker
typecheck.cmo: typecheck.ml ast.cmo
	$(OCAMLC) -c typecheck.ml

# Compile test_parser
test_parser: ast.cmo parser.cmo lexer.cmo test_parser.ml
	$(OCAMLC) -o test_parser ast.cmo parser.cmo lexer.cmo test_parser.ml

# Compile test_scope
test_scope: ast.cmo parser.cmo lexer.cmo scope.cmo test_scope.ml
	$(OCAMLC) -o test_scope ast.cmo parser.cmo lexer.cmo scope.cmo test_scope.ml

# Compile test_typecheck
test_typecheck: ast.cmo parser.cmo lexer.cmo typecheck.cmo test_typecheck.ml
	$(OCAMLC) -o test_typecheck ast.cmo parser.cmo lexer.cmo typecheck.cmo test_typecheck.ml

# Main compiler
cminus: ast.cmo parser.cmo lexer.cmo scope.cmo typecheck.cmo main.ml
	$(OCAMLC) -o cminus ast.cmo parser.cmo lexer.cmo scope.cmo typecheck.cmo main.ml

# Clean up generated files
clean:
	rm -f *.cmo *.cmi lexer.ml parser.ml parser.mli test_parser test_scope test_typecheck cminus test_lexer

.PHONY: all clean