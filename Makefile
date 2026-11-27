OCAMLC    = ocamlc
OCAMLLEX  = ocamllex
OCAMLYACC = ocamlyacc

SRC      = src
TEST_SRC = tests/src
BIN      = bin
FLAGS    = -I $(SRC)

# Modules communs du compilateur (à compléter au fil des questions)
OBJS = $(SRC)/ast.cmo $(SRC)/parser.cmo $(SRC)/lexer.cmo

.PHONY: all clean

all: $(BIN)/test_decoupe $(BIN)/test_parser

# Règles génériques de compilation OCaml
$(SRC)/%.cmi: $(SRC)/%.mli
	$(OCAMLC) $(FLAGS) -c $<

$(SRC)/%.cmo: $(SRC)/%.ml
	$(OCAMLC) $(FLAGS) -c $<

$(TEST_SRC)/%.cmo: $(TEST_SRC)/%.ml
	$(OCAMLC) $(FLAGS) -c $<

# Génération de l'analyseur lexical et syntaxique dans src/
$(SRC)/lexer.ml: $(SRC)/lexer.mll
	$(OCAMLLEX) $<

$(SRC)/parser.ml: $(SRC)/parser.mly
	$(OCAMLYACC) $<

$(SRC)/parser.mli: $(SRC)/parser.ml

# Exécutables de test dans bin/
$(BIN)/test_decoupe: $(SRC)/lexer.cmo $(TEST_SRC)/test_decoupe.cmo
	@mkdir -p $(BIN)
	$(OCAMLC) $(FLAGS) -o $@ $^

$(BIN)/test_parser: $(OBJS) $(TEST_SRC)/test_parser.cmo
	@mkdir -p $(BIN)
	$(OCAMLC) $(FLAGS) -o $@ $^

# Exécutable final du projet (à décommenter à la question 6)
# $(BIN)/little_ada: $(OBJS) $(SRC)/main.cmo
# 	@mkdir -p $(BIN)
# 	$(OCAMLC) $(FLAGS) -o $@ $^

# Dépendances entre interfaces (.cmi) et implémentations (.cmo)
$(SRC)/ast.cmo: $(SRC)/ast.cmi
$(SRC)/parser.cmi: $(SRC)/parser.mli $(SRC)/ast.cmi
$(SRC)/parser.cmo: $(SRC)/ast.cmi $(SRC)/parser.cmi
$(SRC)/lexer.cmo: $(SRC)/parser.cmi

$(TEST_SRC)/test_decoupe.cmo: $(SRC)/lexer.cmo
$(TEST_SRC)/test_parser.cmo: $(SRC)/ast.cmi $(SRC)/parser.cmi $(SRC)/lexer.cmo

clean:
	rm -f $(SRC)/lexer.ml $(SRC)/parser.ml $(SRC)/parser.mli
	rm -f $(SRC)/*.cmo $(SRC)/*.cmi
	rm -f $(TEST_SRC)/*.cmo $(TEST_SRC)/*.cmi
	rm -f $(BIN)/test_decoupe $(BIN)/test_parser $(BIN)/little_ada