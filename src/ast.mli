(* Identifiant simple (noms déclarés, étiquettes, noms de boucles) *)
type ident = string

(* Identifiant qualifié : suite non vide d'identifiants séparés par des points *)
type qualid = ident list

(* Constantes littérales portant leur valeur *)
type constante =
  | Entier of int
  | Double of float
  | Chaine of string

(* Opérateurs unaires : -, not, abs *)
type unop =
  | Negative
  | Not
  | Abs

(* Opérateurs binaires *)
type binop =
  | Plus
  | Minus
  | Times
  | Div
  | Pow
  | Eq
  | Neq
  | Lt
  | Lte
  | Gt
  | Gte
  | Mod
  | Rem
  | And
  | Or
  | Xor
  | AndThen
  | OrElse

(* Modes de passage des paramètres *)
type mode =
  | In
  | Out
  | InOut

(* Paramètre formel d'une procédure ou d'une fonction *)
type param = Param of ident list * mode * qualid

(* Types mutuellement récursifs de l'AST *)
type expression =
  | Id of qualid
  | Cte of constante
  | Unop of unop * expression
  | Binop of expression * binop * expression
  | Call of qualid * expression list

type typ =
  | TypName of qualid
  | TypRange of qualid * expression * expression

type case_choice =
  | ChoiceExpr of expression
  | ChoiceRange of expression * expression
  | ChoiceOthers

  
type instruction =     
  | Null
  | Assign of qualid * expression
  | ProcCall of qualid * expression list
  | Return of expression option
  | Label of ident
  | Goto of ident
  | Exit of ident option * expression option
  | If of (expression * instruction list) list * instruction list option
  | Case of expression * (case_choice list * instruction list) list
  | Loop of ident option * instruction list * ident option
  | While of ident option * expression * instruction list * ident option
  | For of ident option * ident * bool * expression * expression * instruction list * ident option 
  (*#######dans le constructeur du for ça doit etre expression * expression  ou typ 
  car dans l'enoncé : soit deux expressions séparées par .. , soit un type #######################  *)

type declaration =
  (* x, y : [constant] typ [:= expr]; *)
  | DeclVar of ident list * bool * typ option * expression option
  (* type T is range e1 .. e2; *)
  | DeclType of ident * expression * expression
  (* subtype S is typ; *)
  | DeclSubtype of ident * typ
  (* renommage *)
  | DeclRename of ident list * typ * qualid  
  (* specification procedure*)
  | DeclProc of ident * (param list) option 
  (* specification fonction*)
  | DeclFunc of ident * (param list) option * qualid
  (* definition de procedure*)
  | DefProc of declaration 
                 * (declaration list * instruction list * ident option)  (*#####ici finalement je crois que c'est mieux qu'on 
                 fasse comme tu m'avait dit (ou comme tu avais fait ) ########*)

  

  (* definition de fonction*)
  | DefFunc of declaration * (declaration list * instruction list * ident option) 
(* Racine de l'AST : un fichier contient une procédure ou fonction principale *)
type file = declaration