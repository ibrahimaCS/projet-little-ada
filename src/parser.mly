/* parser.mly -- analyseur syntaxique Little  Ada */

%{
    open Ast
%}

%token EQ NEQ LE GE LT GT
%token ABS AND BEGIN CASE CONSTANT ELSE ELSIF END EXIT FOR
%token FUNCTION GOTO IF IN IS LOOP MOD NOT NULL OR OTHERS OUT
%token PROCEDURE RANGE REM RENAMES RETURN REVERSE SUBTYPE THEN
%token TYPE WHEN WHILE XOR
%token PLUS MINUS MULT SLASH POWER
%token ASSIGN ARROW DOTDOT LLABEL RLABEL
%token LPAREN RPAREN COMMA SEMI COLON DOT PIPE
%token <string> IDENT
%token <Ast.const> CONST
%token EOF

%nonassoc POWER
%left PLUS MINUS
%left MULT SLASH MOD REM

%type <Ast.file> file
%start file

%%

file:
    | proc_body EOF { $1 }
    | func_body EOF { $1 }
;

proc_body:
    | PROCEDURE pname params IS decls BEGIN instrs END end_opt SEMI
        { FProc ( ProcSig ($2, $3), $5, $7) }
;

func_body:
    | FUNCTION pname params RETURN qident IS decls BEGIN instrs END end_opt SEMI
        { FFunc (FuncSig ($2, $3, $5), $7, $9) }
;

/* ------------------------------------------------------------- */
pname:
    | IDENT {String.lowercase_ascii $1}
;


/* ------------------------------------------------------------- */
params:
    |  { [] }
    | LPAREN plist RPAREN { $2 }
;

plist:
    | param { [$1] }
    | param SEMI plist { $1 :: $3 }
;

param:
    | idents COLON mode qident { Param ($1, $3, $4)}
;

mode:
    |  { MNone }
    | IN { Min }
    | OUT { MOut }
    | IN OUT { MInOut }
;


/* ------------------------------------------------------------- */
decls:
    |  { [] }
    | decl decls { $1 :: $2 }
;

decl:
    | idents COLON CONSTANT type_opt init_opt SEMI
        { DObject (ObjDecl ($1, true,  $4, $5)) }
    | idents COLON type_expr SEMI
        { DObject (ObjDecl ($1, false, Present $3, Nothing)) }
    | idents COLON type_expr ASSIGN expr SEMI
        { DObject (ObjDecl ($1, false, Present $3, Present $5)) }
    | idents COLON type_expr RENAMES qident SEMI
        { DRename ($1, $3, $5) }
    | TYPE IDENT IS RANGE expr DOTDOT expr SEMI
        { DType (String.lowercase_ascii $2, $5, $7) }
    | SUBTYPE IDENT IS type_expr SEMI
        { DSubtype (String.lowercase_ascii $2, $4) }
    | proc_decl { $1 }
    | func_decl { $1 }
;

type_opt:
    | { Nothing }
    | type_expr { Present $1 }
;

init_opt:
    | { Nothing }
    | ASSIGN expr { Present $2 }
;

proc_decl:
    | PROCEDURE pname params SEMI
        { DProcSpec (ProcSig ($2, $3)) }
    | PROCEDURE pname params IS decls BEGIN instrs END end_opt SEMI
        { DProcBody (ProcSig ($2, $3), $5, $7) }
;

func_decl:
    | FUNCTION pname params RETURN qident SEMI
        { DFuncSpec (FuncSig ($2, $3, $5)) }
    | FUNCTION pname params RETURN qident IS decls BEGIN instrs END end_opt SEMI
        { DFuncBody (FuncSig ($2, $3, $5), $7, $9) }
;

/* ------------------------------------------------------------- */
idents:
    | IDENT { [String.lowercase_ascii $1] }
    | IDENT COMMA idents { String.lowercase_ascii $1 :: $3 }
;

qident:
    | IDENT { [String.lowercase_ascii $1] }
    | IDENT DOT qident { String.lowercase_ascii $1 :: $3 }
;

type_expr:
    | qident { TName $1 }
    | qident RANGE expr DOTDOT expr { TRange ($1, $3, $5) }
;

/* ------------------------------------------------------------- */
instrs:
    | instr { [$1] }
    | instr instrs  { $1 :: $2 }
;

instr:
    | labels body { Instr ($1, $2) }
;

labels:
    | { [] }
    | LLABEL IDENT RLABEL labels  { String.lowercase_ascii $2::$4 }
;

body:
    | NULL SEMI  { INull }
    | qident ASSIGN expr SEMI  { IAssign($1, $3) }
    | qident SEMI  { ICall($1, []) }
    | qident LPAREN exprs RPAREN SEMI  { ICall($1, $3) }
    | loop_label LOOP instrs END LOOP end_label SEMI  { ILoop ($1, $3) }
    | loop_label WHILE expr LOOP instrs END LOOP end_label SEMI  { IWhile($1, $3, $5) }
    | loop_label FOR IDENT IN rev_opt for_range LOOP instrs END LOOP end_label SEMI
            { IFor($1, String.lowercase_ascii $3, $5, $6, $8) }
    | IF expr THEN instrs elsifs else_opt END IF SEMI
        { IIf(($2, $4) :: $5, $6) }
    | CASE expr IS alts END CASE SEMI  { ICase ($2, $4) }
    | GOTO IDENT SEMI  { IGoto (String.lowercase_ascii $2) }
    | EXIT exit_name exit_cond SEMI  { IExit ($2, $3) }
    | RETURN SEMI  { IReturnP }
    | RETURN expr SEMI  { IReturnF $2 }
;


loop_label:
    | { Nothing }
    | IDENT COLON  { Present (String.lowercase_ascii $1) }
;

end_label:
    | { Nothing }
    | IDENT { Present (String.lowercase_ascii $1) }
;

rev_opt:
    | { Nothing }
    | REVERSE { true }
;

for_range:
    | expr DOTDOT expr  { FRExprs ($1, $3) }
    | type_expr { FRType $1 }
;

elsifs:
    | { [] }
    | ELSIF expr THEN instrs elsifs { ($2, $4) :: $5 }
;

else_opt:
    | { Nothing }
    | ELSE instrs { Present $2 }
;

exit_cond:
    | { Nothing }
    | WHEN expr  { Present $2 }
;

exit_name:
    | { Nothing }
    | IDENT { Present (String.lowercase_ascii $1) }
;

/* ------------------------------------------------------------- */

alts:
    | alt { [$1] }
    | alt alts { $1 :: $2 }
;

alt:
    | WHEN choices ARROW instrs { Alt ($2, $4) }
;

choices:
    | choice { [$1] }
    | choice PIPE choices  { $1 :: $3 }
;

choice:
    | OTHERS { ChOthers }
    | expr { ChExpr $1 }
    | expr DOTDOT expr  { ChRange ($1, $3) }
;


/* ------------------------------------------------------------- */
end_opt:
    |  { Nothing }
    | pname { Present $1 }
;

/* ------------------------------------------------------------- */
exprs:
    | expr { [$1] }
    | expr COMMA exprs { $1 :: $3 }
;

expr:
    | expr_cmp { $1 }
    | expr_cmp op_log expr_cmp { EBinop ($1, $2, $3) }
;

op_log:
    | AND { And }
    | OR { Or }
    | XOR  { Xor }
    | AND THEN  { AndThen }
    | OR  ELSE  { OrElse }
;

expr_cmp:
    | expr_add  { $1 }
    | expr_add op_cmp expr_add { EBinop ($1, $2, $3) }
;

op_cmp:
    | EQ { Eq }
    | NEQ { Neq }
    | LE { Le }
    | GE { Ge }
    | LT { Lt }
    | GT { Gt }
;

expr_add:
    | expr_mul { $1 }
    | expr_add op_add expr_mul  { EBinop ($1, $2, $3) }
    | MINUS expr_mul { EUnop (UMinus, $2) }
;

op_add:
    | PLUS { Add }
    | MINUS { Sub }
;

expr_mul:
    | expr_pow  { $1 }
    | expr_mul op_mul expr_pow  { EBinop ($1, $2, $3) }
;

op_mul:
    | MULT { Mul }
    | SLASH { Div }
    | MOD { Mod }
    | REM { Rem }
;

expr_pow:
    | expr_unary power_tail  { match $2 with
                            | Nothing -> $1
                            | Present e -> EBinop ($1, Pow, e) }
;

power_tail:
    | { Nothing }
    | POWER expr_unary { Present $2 }
;

expr_unary:
    | ABS expr_pow  { EUnop (UAbs, $2) }
    | NOT expr_pow  { EUnop (UNot, $2) }
    | CONST  { EConst $1 }
    | qident  { EIdent $1 }
    | qident LPAREN exprs RPAREN  { ECall ($1, $3) }
    | LPAREN expr RPAREN { $2 }
;

