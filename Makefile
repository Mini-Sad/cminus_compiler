# Makefile for C⁻ compiler

OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc

all: test_parser

# Generate parser (this creates parser.ml and parser.mli with token type)
parser.ml parser.mli: parser.mly ast.cmo
	$(OCAMLYACC) parser.mly

# Generate lexer
lexer.ml: lexer.mll parser.cmi
	$(OCAMLLEX) lexer.mll

# Compile AST
ast.cmo: ast.ml
	$(OCAMLC) -c ast.ml

# Compile parser interface (this defines the token type!)
parser.cmi: parser.mli ast.cmo
	$(OCAMLC) -c parser.mli

# Compile parser implementation
parser.cmo: parser.ml parser.cmi
	$(OCAMLC) -c parser.ml

# Compile lexer
lexer.cmo: lexer.ml parser.cmi
	$(OCAMLC) -c lexer.ml

# Compile test
test_parser: ast.cmo parser.cmo lexer.cmo test_parser.ml
	$(OCAMLC) -o test_parser ast.cmo parser.cmo lexer.cmo test_parser.ml

clean:
	rm -f *.cmo *.cmi lexer.ml parser.ml parser.mli test_parser test_lexer

.PHONY: all clean