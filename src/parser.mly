/* parser.mly -- analyseur syntaxique Little  Ada */

%{
    open Ast
%}

%token EQ NEQ LTE GTE LT GT
%token ABS AND BEGIN CASE CONSTANT ELSE ELSIF END EXIT FOR
%token FUNCTION GOTO IF IN IS LOOP MOD NOT NULL OR OTHERS OUT
%token PROCEDURE RANGE REM RENAMES RETURN REVERSE SUBTYPE THEN
%token TYPE WHEN WHILE XOR
%token PLUS MINUS TIMES SLASH POWER
%token ASSIGN ARROW DOTDOT LLABEL RLABEL
%token LPAREN RPAREN COMMA SEMI COLON DOT PIPE
%token <string> IDENT
%token <Ast.constante> CONST
%token EOF

%left AND OR
%left EQ NEQ LTE GTE LT GT
%left PLUS MINUS
%left TIMES SLASH MOD REM
%nonassoc ABS NOT POWER

%type <Ast.file> file
%start file

%%

file:
    | proc_body EOF { $1 }
    | func_body EOF { $1 }
;

proc_body:
    | PROCEDURE IDENT params IS decls BEGIN instrs END end_opt SEMI
        { DefProc (DeclProc ($2, $3), ($5, $7, $9)) }
;

func_body:
    | FUNCTION IDENT params RETURN qident IS decls BEGIN instrs END end_opt SEMI
        { DefFunc (DeclFunc ($2, $3, $5), ($7, $9, $11)) }
;


/* ------------------------------------------------------------- */
params:
    |                            { None }
    | LPAREN plist RPAREN        { Some $2 }
;

plist:
    | param { [$1] }
    | param SEMI plist { $1 :: $3 }
;

param:
    | idents COLON mode qident { Param ($1, $3, $4)}
;

mode:
    |              { In }
    | IN           { In }
    | OUT          { Out }
    | IN OUT       { InOut }
;


/* ------------------------------------------------------------- */
decls:
    |  { [] }
    | decl decls { $1 :: $2 }
;

decl:
    | idents COLON CONSTANT type_opt init_opt SEMI
        { DeclVar ($1, true, $4, $5) }
    /*J'ai plutôt décider d'utiliser init_opt au lieu de type_opt, car
    type_opt accepterait X : ;
    Mais avec init_opt on peut avoir X : Integer ; ou X : Integer := 5 ;*/
    | idents COLON type_expr init_opt SEMI           /* t'a deja définis type_opt pourquoi ne pas l'utiliser*/
        { DeclVar ($1, false, Some $3, $4) }
    
    /* T'as raison ici, c'est maintenant pris en compte dans le précédent
    | idents COLON type_expr ASSIGN expr SEMI /t'a deja definis init_opt pourquoi ne pas l'utiliser/
        { DeclVar ($1, false, Some $3, Some $5) } */
    
    | idents COLON type_expr RENAMES qident SEMI
        { DeclRename ($1, $3, $5) }
    
    | TYPE IDENT IS RANGE expr DOTDOT expr SEMI
        { DeclType (String.lowercase_ascii $2, $5, $7) }
    | SUBTYPE IDENT IS type_expr SEMI
        { DeclSubtype (String.lowercase_ascii $2, $4) }
    | proc_decl { $1 }
    | func_decl { $1 }
;

type_opt:
    | { None }
    | type_expr { Some $1 }
;

init_opt:
    | { None }
    | ASSIGN expr  { Some $2 }
;


proc_decl:
    | PROCEDURE IDENT params SEMI
        { DeclProc ($2, $3) }
    | proc_body { $1 }  /*c'est proc_body non ? */
;

func_decl:
    | FUNCTION IDENT params RETURN qident SEMI
        { DeclFunc ($2, $3, $5) }
    | func_body { $1 }  /*c'est func_body non ? */
;


/* ------------------------------------------------------------- */
idents:
    | IDENT { [$1] }
    | IDENT COMMA idents { $1 :: $3 }
;

qident:
    | IDENT { [$1] }
    | IDENT DOT qident {  $1 :: $3 }
;

type_expr:
    | qident { TypName $1 }
    | qident RANGE expr DOTDOT expr  { TypRange ($1, $3, $5) }
;

/* ------------------------------------------------------------- */
instrs:
    | instr { [$1] }
    | instr instrs  { $1 :: $2 }
;

instr:
    | LLABEL IDENT RLABEL { Label (String.lowercase_ascii $2) }
    | body  { $1 }
;

body:
    | NULL SEMI  { Null }
    | qident ASSIGN expr SEMI  { Assign ($1, $3) }
    | qident SEMI  { ProcCall ($1, []) }
    | qident LPAREN exprs RPAREN SEMI    { ProcCall ($1, $3) }
    | loop_label LOOP instrs END LOOP end_label SEMI
        { Loop ($1, $3, $6) }
    | loop_label WHILE expr LOOP instrs END LOOP end_label SEMI
        { While ($1, $3, $5, $8) }
    | loop_label FOR IDENT IN rev_opt for_range LOOP instrs END LOOP end_label SEMI
        { For ($1, String.lowercase_ascii $3, $5, $6, $8, $11) }
    | IF expr THEN instrs elsifs else_opt END IF SEMI
        { If (($2, $4) :: $5, $6) }
    | CASE expr IS alts END CASE SEMI
        { Case ($2, $4) }
    | GOTO IDENT SEMI
        { Goto (String.lowercase_ascii $2) }
    | EXIT exit_name exit_cond SEMI
        { Exit ($2, $3) }
    | RETURN SEMI      { Return None }
    | RETURN expr SEMI    { Return (Some $2) }
;

for_range:
    | expr DOTDOT expr    { FRExprs ($1, $3) }
    | type_expr           { FRType $1 }
;


loop_label:
    |              { None }
    | IDENT COLON  { Some (String.lowercase_ascii $1) }
;

end_label:
    |              { None }
    | IDENT        { Some (String.lowercase_ascii $1) }
;

rev_opt:
    |              { false }
    | REVERSE      { true }
;


elsifs:
    | { [] }
    | ELSIF expr THEN instrs elsifs { ($2, $4) :: $5 }
;

else_opt:
    |              { None }
    | ELSE instrs  { Some $2 }
;

exit_cond:
    |              { None }
    | WHEN expr    { Some $2 }
;

exit_name:
    |              { None }
    | IDENT        { Some (String.lowercase_ascii $1) }
;

/* ------------------------------------------------------------- */

alts:
    | alt { [$1] }
    | alt alts { $1 :: $2 }
;

alt:
    | WHEN choices ARROW instrs          { ($2, $4) }
;

choices:
    | choice                             { [$1] }
    | choice PIPE choices                { $1 :: $3 }
;

choice:
    | OTHERS                             { ChoiceOthers }
    | expr                               { ChoiceExpr $1 }
    | expr DOTDOT expr                   { ChoiceRange ($1, $3) }
;


/* ------------------------------------------------------------- */
end_opt:
    |              { None }
    | IDENT        { Some (String.lowercase_ascii $1) }
;

/* ------------------------------------------------------------- */
exprs:
    | expr { [$1] }
    | expr COMMA exprs { $1 :: $3 }
;

expr:
    | expr_cmp                           { $1 }
    | expr_cmp op_log expr_cmp           { Binop ($1, $2, $3) }
;


op_log:
    | AND { And }
    | OR { Or }
    | XOR  { Xor }
    | AND THEN  { AndThen }
    | OR  ELSE  { OrElse }
;

expr_cmp:
    | expr_add                           { $1 }
    | expr_add op_cmp expr_add           { Binop ($1, $2, $3) }
;

op_cmp:
    | EQ                                 { Eq }
    | NEQ                                { Neq }
    | LTE                                { Lte }
    | GTE                                { Gte }
    | LT                                 { Lt }
    | GT                                 { Gt }
;

expr_add:
    | expr_mul                           { $1 }
    | expr_add op_add expr_mul           { Binop ($1, $2, $3) }
    | MINUS expr_mul                     { Unop (Negative, $2) }
;

op_add:
    | PLUS                               { Plus }
    | MINUS                              { Minus }
;

expr_mul:
    | expr_pow                           { $1 }
    | expr_mul op_mul expr_pow           { Binop ($1, $2, $3) }
;

op_mul:
    | TIMES                              { Times }
    | SLASH                              { Div }
    | MOD                                { Mod }
    | REM                                { Rem }
;

expr_pow:
    | expr_primary                       { $1 }
    | expr_primary POWER expr_primary    { Binop ($1, Pow, $3) }
    | ABS expr_primary                   { Unop (Abs, $2) }
    | NOT expr_primary                   { Unop (Not, $2) }
;
expr_primary:
    | CONST                              { Cte $1 }
    | qident                             { Id $1 }
    | qident LPAREN exprs RPAREN         { Call ($1, $3) }
    | LPAREN expr RPAREN                 { $2 }
;

