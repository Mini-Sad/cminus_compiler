# Makefile pour le compilateur C-

OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc

EXEC = cminus
SOURCES = ast.ml parser.ml lexer.ml scope.ml typecheck.ml main.ml

all: $(EXEC)

lexer.ml: lexer.mll
	$(OCAMLLEX) lexer.mll

parser.ml parser.mli: parser.mly
	$(OCAMLYACC) parser.mly

ast.cmo: ast.ml
	$(OCAMLC) -c ast.ml

parser.cmo: parser.ml ast.cmo
	$(OCAMLC) -c parser.mli
	$(OCAMLC) -c parser.ml

lexer.cmo: lexer.ml parser.cmo
	$(OCAMLC) -c lexer.ml

scope.cmo: scope.ml ast.cmo
	$(OCAMLC) -c scope.ml

typecheck.cmo: typecheck.ml ast.cmo
	$(OCAMLC) -c typecheck.ml

main.cmo: main.ml ast.cmo parser.cmo lexer.cmo scope.cmo typecheck.cmo
	$(OCAMLC) -c main.ml

$(EXEC): ast.cmo parser.cmo lexer.cmo scope.cmo typecheck.cmo main.cmo
	$(OCAMLC) -o $(EXEC) ast.cmo parser.cmo lexer.cmo scope.cmo typecheck.cmo main.cmo

clean:
	rm -f *.cmo *.cmi lexer.ml parser.ml parser.mli $(EXEC)

test: $(EXEC)
	./$(EXEC) test.c

.PHONY: all clean test
