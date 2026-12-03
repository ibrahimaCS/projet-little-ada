(* print_consts.ml - prints every literal constant found in the AST *)

open Ast

(* prints one constant per line *)
let print_const = function
    | Entier v -> Printf.printf "%d\n" v
    | Double v -> Printf.printf "%g\n" v
    | Chaine s -> Printf.printf "\"%s\"\n" s

(* only Cte prints, the rest just walks into sub-expressions *)
let rec visit_expr e =
    match e with
    | Cte c -> print_const c
    | Id _ -> ()
    | Unop (_, e1) -> visit_expr e1
    | Binop (e1, _, e2) -> visit_expr e1; visit_expr e2
    | Call (_, args) -> List.iter visit_expr args

(* a type can carry bounds with constants inside *)
and visit_type_expr t =
    match t with
    | TypName _ -> ()
    | TypRange (_, lo, hi) -> visit_expr lo; visit_expr hi

(* a case choice is a single value, a range, or others *)
and visit_choice = function
    | ChoiceExpr e -> visit_expr e
    | ChoiceRange (a, b) -> visit_expr a; visit_expr b
    | ChoiceOthers -> ()

and visit_alt (choices, body) =
    List.iter visit_choice choices;
    List.iter visit_instr body

(* for i in 1..10 -> FRExprs  ;  for i in T -> FRType *)
and visit_for_range fr =
    match fr with
    | FRExprs (e1, e2) -> visit_expr e1; visit_expr e2
    | FRType t -> visit_type_expr t

and visit_instr i =
    match i with
    (* nothing to look inside *)
    | Null | Label _ | Goto _ -> ()
    | Assign (_, e) -> visit_expr e
    | ProcCall (_, args) -> List.iter visit_expr args
    | Return None | Exit (_, None) -> ()
    | Return (Some e) | Exit (_, Some e) -> visit_expr e
    | Loop (_, body, _) -> List.iter visit_instr body
    | While (_, c, body, _) ->
        visit_expr c;
        List.iter visit_instr body
    | For (_, _, _, fr, body, _) ->
        visit_for_range fr;
        List.iter visit_instr body
    | If (branches, elseb) ->
        (* each branch is a (cond, body) pair *)
        List.iter (fun (c, body) ->
            visit_expr c;
            List.iter visit_instr body
        ) branches;
        (match elseb with
        | None -> ()
        | Some b -> List.iter visit_instr b)
    | Case (e, alts) ->
        visit_expr e;
        List.iter visit_alt alts

and visit_decl d =
    match d with
    | DeclVar (_, _, ty_opt, init_opt) ->
        (* a var can have a type and/or an init, both optional *)
        (match ty_opt with
        | None -> ()
        | Some t -> visit_type_expr t);
        (match init_opt with
        | None -> ()
        | Some e -> visit_expr e)
    | DeclType (_, a, b) -> visit_expr a; visit_expr b
    | DeclSubtype (_, t) -> visit_type_expr t
    | DeclRename (_, t, _) -> visit_type_expr t
    (* pure specs have no constants *)
    | DeclProc _ | DeclFunc _ -> ()
    (* same walk for proc and func bodies *)
    | DefProc (_, (decls, body, _))
    | DefFunc (_, (decls, body, _)) ->
        List.iter visit_decl decls;
        List.iter visit_instr body

(* entry point: a file is always a proc or a func *)
let print_consts f =
    match f with
    | DefProc (_, (decls, body, _))
    | DefFunc (_, (decls, body, _)) ->
        List.iter visit_decl decls;
        List.iter visit_instr body
    | _ -> ()

