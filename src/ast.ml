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

type for_range =
  | ForExprs of expression * expression
  | ForType of typ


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
  | For of ident option * ident * bool * for_range * instruction list * ident option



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
  | DeclProc of ident * param list option
  (* specification fonction*)
  | DeclFunc of ident * param list option * qualid
  (* definition de procedure*)
  | DefProc of ident * param list option * declaration list * instruction list * ident option

  (* definiti on de fonction*)
  | DefFunc of ident * param list option * qualid * declaration list * instruction list * ident option 
(* Racine de l'AST : un fichier contient une procédure ou fonction principale *)
type file = declaration



(**Définition des fonctions auxiliaires pour la fonction  print_consts *)

let print_constante cte = 
  match cte with 
  | Entier i -> Printf.printf "%i\n"  i 
  | Double d -> Printf.printf "%g\n" d
  | Chaine s -> Printf.printf "%s\n" s 



let rec print_consts_expr expr = 
  match expr with 
  | Cte c -> print_constante c 
  | Unop(_, c ) -> print_consts_expr c
  | Binop( a,_, b) -> print_consts_expr a ; print_consts_expr b  
  | Call (_ , l) -> List.iter   print_consts_expr  l 
  | _ -> ()

let print_consts_typ t =
  match t with 
   
  | TypName _ -> ()
  | TypRange(_,e1,e2) -> print_consts_expr e1 ; print_consts_expr e2

let print_consts_choice choice =
  match choice with
  | ChoiceExpr e -> print_consts_expr e
  | ChoiceRange (e1, e2) -> print_consts_expr e1; print_consts_expr e2
  | ChoiceOthers -> ()

let rec print_consts_instr instr =
  match instr with 
  | Assign(_, e) -> print_consts_expr e 
  | ProcCall (_,l) ->  List.iter   print_consts_expr  l 
  | Return e_opt -> Option.iter print_consts_expr e_opt 
  | Exit (_,e_opt) -> Option.iter print_consts_expr e_opt
  
  | If (a, b_opt) ->  List.iter ( fun x -> 
                                    let (expr, l) = x in 
                                    print_consts_expr expr ; 
                                    List.iter print_consts_instr l ) a 
                  ;
                  Option.iter (List.iter print_consts_instr ) b_opt 
  
  | Case (expr, branches) ->print_consts_expr expr;
                                List.iter (fun (choices, instrs) ->
                                  List.iter print_consts_choice choices;
                                  List.iter print_consts_instr instrs
                                ) branches
  | Loop (_,instrlist,_) ->  List.iter  print_consts_instr   instrlist
  
  | While(_,expr,instrlist,_) -> print_consts_expr expr 
                                ;
                                List.iter  print_consts_instr  instrlist 
  
  | For(_,_,_,range,instrlist,_) -> (match range with 
                                    ForExprs(e1,e2) -> print_consts_expr e1 ; print_consts_expr e2 
                                    | ForType t -> print_consts_typ t)

                                ;
                                List.iter  print_consts_instr  instrlist
  
  | _ -> ()

  let rec print_consts_decl decl =
    match decl with 
      | DeclVar(_,_,t_opt,expr) -> Option.iter print_consts_typ t_opt ;
                                    Option.iter print_consts_expr expr

      | DeclType(_,e1,e2) ->  print_consts_expr e1 ; print_consts_expr e2
      
      | DeclSubtype(_,t) ->  print_consts_typ t
      
      | DeclRename(_,t,_) -> print_consts_typ t   
  
      | DefProc (_,_,decls,instrs,_) -> List.iter  print_consts_decl  decls 
                                        ;
                                        List.iter print_consts_instr instrs 

  (* definiti on de fonction*)
      | DefFunc(_,_,_,decls,instrs,_) -> List.iter print_consts_decl  decls 
                                        ;
                                        List.iter  print_consts_instr  instrs 
      | _ -> ()

  let print_consts fi =
      print_consts_decl fi 


(*fonction check_modes*)

let check_modes fi = 

       

 
