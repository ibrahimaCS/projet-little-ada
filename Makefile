#  Makefile du projet Little Ada
#  Usage :
#    make  -> compile l'exécutable « little_ada »
#    make clean   -> supprime les fichiers compilés
#    make test    -> lance l'exécutable sur toutes les entrées

OCAMLC = ocamlc
OCAMLLEX  = ocamllex
OCAMLYACC = ocamlyacc

SRC = src
OBJS = $(SRC)/ast.cmo \
            $(SRC)/parser.cmo  \
            $(SRC)/lexer.cmo \
            $(SRC)/print_consts.cmo \
            $(SRC)/check_scope.cmo  \
            $(SRC)/check_modes.cmo  \
            $(SRC)/check_types.cmo  \
            $(SRC)/main.cmo

TARGET = little_ada

.PHONY: all clean test

all: $(TARGET)

$(TARGET): $(OBJS)
	$(OCAMLC) -o $@ $(OBJS)

# generic rules
$(SRC)/%.cmo: $(SRC)/%.ml
	$(OCAMLC) -c -I $(SRC) -o $@ $<

$(SRC)/%.cmi: $(SRC)/%.mli
	$(OCAMLC) -c -I $(SRC) -o $@ $<

# parser / lexer generation
$(SRC)/parser.ml $(SRC)/parser.mli: $(SRC)/parser.mly
	$(OCAMLYACC) $(SRC)/parser.mly

$(SRC)/lexer.ml: $(SRC)/lexer.mll $(SRC)/parser.cmi
	$(OCAMLLEX) $(SRC)/lexer.mll

# inter-module deps
$(SRC)/parser.cmi:  $(SRC)/ast.cmo
$(SRC)/parser.cmo:  $(SRC)/ast.cmo $(SRC)/parser.cmi
$(SRC)/lexer.cmo:   $(SRC)/ast.cmo $(SRC)/parser.cmi
$(SRC)/env.cmo:  $(SRC)/ast.cmo
$(SRC)/print_consts.cmo:   $(SRC)/ast.cmo
$(SRC)/check_scope.cmo:   $(SRC)/ast.cmo
$(SRC)/check_modes.cmo:   $(SRC)/ast.cmo
$(SRC)/check_types.cmo:   $(SRC)/ast.cmo
$(SRC)/main.cmo:  $(SRC)/ast.cmo $(SRC)/parser.cmi $(SRC)/lexer.cmo \
							$(SRC)/print_consts.cmo \
							$(SRC)/check_scope.cmo $(SRC)/check_modes.cmo \
							$(SRC)/check_types.cmo


#clean
clean:
	rm -f $(SRC)/*.cmo $(SRC)/*.cmi $(SRC)/parser.ml $(SRC)/parser.mli \
			$(SRC)/lexer.ml $(TARGET) \
			$(SRC)/tp $(SRC)/test_parse.cmo


test: all
	@echo "--- Tests OK (devraient tous passer) ---"
	@for f in tests/src/testsFiles/OK/*; do \
		out=$$(./$(TARGET) "$$f" > /dev/null 2>&1 ; echo $$?); \
		if [ "$$out" = "0" ]; then echo "  OK   $$(basename $$f)"; \
		else echo "  ECHEC $$(basename $$f) (rc=$$out)"; fi; \
	done
	@echo "--- Tests KO (devraient tous échouer) ---"
	@for f in tests/src/testsFiles/KO/*; do \
		out=$$(./$(TARGET) "$$f" > /dev/null 2>&1 ; echo $$?); \
		if [ "$$out" != "0" ]; then echo "  REJET $$(basename $$f) (rc=$$out)"; \
		else echo "  FAUX  POSITIF $$(basename $$f)"; fi; \
	done

