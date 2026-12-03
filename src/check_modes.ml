(* check_modes.ml *)
(* forbids: writing to a const or in-param, reading an out-param *)

open Ast

let error_count = ref 0

let error msg =
    incr error_count;
    Printf.eprintf "Erreur de mode : %s\n" msg

(* 4 categories are enough: a variable and an in-out behave the same *)
type kind =
    | ReadOnly   (* const, in-param, for loop var *)
    | ReadWrite  (* variable, in-out *)
    | WriteOnly  (* out-param *)
    | Callable of param list option


let mode_to_kind = function
    | In -> ReadOnly
    | Out -> WriteOnly
    | InOut -> ReadWrite

(* only look at the last component of a qualified id *)
let lookup env qid =
    let name = List.nth qid (List.length qid - 1) in
    List.assoc_opt name env


let is_writable = function
    | None -> true          (* unknown: let it pass, scope deals with it *)
    | Some ReadWrite -> true
    | Some WriteOnly -> true
    | Some _ -> false

let is_readable = function
    | None -> true
    | Some WriteOnly -> false
    | Some _ -> true

let check_assign env q =
    if not (is_writable (lookup env q)) then
        error ("affectation interdite vers " ^ String.concat "." q)

let check_read env q =
    if not (is_readable (lookup env q)) then
        error ("lecture interdite de " ^ String.concat "." q)


let rec check_expr env e =
    match e with
    | Cte _ -> ()
    | Id q -> check_read env q
    | Unop (_, e1) -> check_expr env e1
    | Binop (a, _, b) -> check_expr env a; check_expr env b
    | Call (_, args) -> List.iter (check_expr env) args


let get_params env qid =
    match lookup env qid with
    | Some (Callable ps) -> ps
    | _ -> None

let params_or_empty = function
    | None -> []
    | Some xs -> xs

(* "a, b : in T" gives [In; In], one mode per name *)
let rec expand_modes = function
    | [] -> []
    | Param (names, m, _) :: rest ->
        List.map (fun _ -> m) names @ expand_modes rest


(* checks the args against the expected modes *)
let rec check_args env args modes =
    match args, modes with
    | [], _ -> ()
    | a :: ar, [] ->
        (* no more modes: assume read-only *)
        check_expr env a;
        check_args env ar []
    | a :: ar, m :: mr ->
        (match m with
        | In -> check_expr env a
        | Out ->
            (match a with
                | Id qa -> check_assign env qa
                | _ -> error "argument en mode out doit être un identifiant")
        | InOut ->
            check_expr env a;
            (match a with
                | Id qa -> check_assign env qa
                | _ -> error "argument en mode in out doit être un identifiant"));
        check_args env ar mr


let check_call env q args =
    let modes =
        match get_params env q with
        | None -> List.map (fun _ -> In) args   (* unknown: assume in *)
        | Some ps -> expand_modes ps
    in
    check_args env args modes


let rec params_to_env = function
    | [] -> []
    | Param (names, m, _) :: rest ->
        let k = mode_to_kind m in
        List.map (fun n -> (n, k)) names @ params_to_env rest


(* turns a block of declarations into (name, kind) entries *)
let rec collect_decls = function
    | [] -> []
    | d :: rest ->
        let e = match d with
            | DeclVar (ids, true, _, _) -> List.map (fun n -> (n, ReadOnly)) ids
            | DeclVar (ids, false, _, _) -> List.map (fun n -> (n, ReadWrite)) ids
            | DeclRename (ids, _, _) -> List.map (fun n -> (n, ReadWrite)) ids
            | DeclProc (name, ps) -> [(name, Callable ps)]
            | DeclFunc (name, ps, _) -> [(name, Callable ps)]
            | DefProc (DeclProc (name, ps), _) -> [(name, Callable ps)]
            | DefFunc (DeclFunc (name, ps, _), _) -> [(name, Callable ps)]
            | _ -> []
        in
        e @ collect_decls rest


let rec check_instr env i =
    match i with
    | Null | Label _ | Goto _ -> ()
    | Assign (q, e) ->
        check_assign env q;
        check_expr env e
    | ProcCall (q, args) -> check_call env q args
    | Return None | Exit (_, None) -> ()
    | Return (Some e) | Exit (_, Some e) -> check_expr env e
    | Loop (_, body, _) -> List.iter (check_instr env) body
    | While (_, c, body, _) ->
        check_expr env c;
        List.iter (check_instr env) body
    | For (_, var, _, fr, body, _) ->
        (* the loop var is bound inside the body only, and is read-only *)
        (match fr with
        | FRExprs (e1, e2) -> check_expr env e1; check_expr env e2
        | FRType _ -> ());
        let env' = (var, ReadOnly) :: env in
        List.iter (check_instr env') body
    | If (branches, elseb) ->
        List.iter (fun (c, body) ->
            check_expr env c;
            List.iter (check_instr env) body
        ) branches;
        (match elseb with
        | None -> ()
        | Some b -> List.iter (check_instr env) b)
    | Case (e, alts) ->
        check_expr env e;
        List.iter (fun (choices, body) ->
            List.iter (fun c ->
            match c with
            | ChoiceExpr e -> check_expr env e
            | ChoiceRange (a, b) -> check_expr env a; check_expr env b
            | ChoiceOthers -> ()
            ) choices;
            List.iter (check_instr env) body
        ) alts


(* env already contains every declaration visible in this scope *)
let rec check_decls env decls =
    List.iter (fun d ->
        match d with
        | DeclVar (_, _, _, Some e) -> check_expr env e
        | DeclType (_, lo, hi) ->
            check_expr env lo;
            check_expr env hi
        | DefProc (DeclProc (_, params_opt), (sub_decls, body, _))
        | DefFunc (DeclFunc (_, params_opt, _), (sub_decls, body, _)) ->
            let sub_env =
            params_to_env (params_or_empty params_opt)
            @ collect_decls sub_decls
            @ env
            in
            check_decls sub_env sub_decls;
            List.iter (check_instr sub_env) body
        | _ -> ()
    ) decls


let check_modes f =
    error_count := 0;
    let top_env = collect_decls [f] in
    check_decls top_env [f];
    !error_count = 0

