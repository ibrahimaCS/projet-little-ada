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

(* true if a is a prefix of b *)
let rec starts_with a b =
    match a, b with
    | [], _ -> true
    | _, [] -> false
    | x::xs, y::ys -> x = y && starts_with xs ys


(* true if sub appears as a contiguous sub-sequence anywhere in lst *)
let is_sub_seq sub lst =
    let rec aux l =
        match l with
        | [] -> sub = []
        | _ :: xs -> starts_with sub l || aux xs
    in aux lst


(* look up the mode of a qualified id.
    if the path doesn't match the enclosing procs, return None
   so the mode check stays quiet (scope will report it) *)
let lookup env anc qid =
    let last = List.nth qid (List.length qid - 1) in
    let prefix =
        match List.rev qid with
        | _ :: rest -> List.rev rest
        | [] -> []
    in
    if prefix <> [] && not (is_sub_seq prefix anc) then None
    else List.assoc_opt last env


let is_writable = function
    | None -> true          (* unknown: let it pass, scope deals with it *)
    | Some ReadWrite -> true
    | Some WriteOnly -> true
    | Some _ -> false

let is_readable = function
    | None -> true
    | Some WriteOnly -> false
    | Some _ -> true

let check_assign env anc q =
    if not (is_writable (lookup env anc q)) then
        error ("affectation interdite vers " ^ String.concat "." q)

let check_read env anc q =
    if not (is_readable (lookup env anc q)) then
        error ("lecture interdite de " ^ String.concat "." q)


let rec check_expr env anc e =
    match e with
    | Cte _ -> ()
    | Id q -> check_read env anc q
    | Unop (_, e1) -> check_expr env anc e1
    | Binop (a, _, b) -> check_expr env anc a; check_expr env anc b
    | Call (_, args) -> List.iter (check_expr env anc) args


let get_params env anc qid =
    match lookup env anc qid with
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


let rec check_args env anc args modes =
    match args, modes with
    | [], _ -> ()
    | a :: ar, [] ->
        check_expr env anc a;
        check_args env anc ar []
    | a :: ar, m :: mr ->
        (match m with
        | In -> check_expr env anc a
        | Out ->
            (match a with
                | Id qa -> check_assign env anc qa
                | _ -> error "argument en mode out doit être un identifiant")
        | InOut ->
            check_expr env anc a;
            (match a with
                | Id qa -> check_assign env anc qa
                | _ -> error "argument en mode in out doit être un identifiant"));
        check_args env anc ar mr


 and  check_call env anc q args =
    let modes =
        match get_params env anc q with
        | None -> List.map (fun _ -> In) args
        | Some ps -> expand_modes ps
    in
    check_args env anc args modes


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


let rec check_instr env anc i =
    match i with
    | Null | Label _ | Goto _ -> ()
    | Assign (q, e) ->
        check_assign env anc q;
        check_expr env anc e
    | ProcCall (q, args) -> check_call env anc q args
    | Return None | Exit (_, None) -> ()
    | Return (Some e) | Exit (_, Some e) -> check_expr env anc e
    | Loop (_, body, _) -> List.iter (check_instr env anc) body
    | While (_, c, body, _) ->
        check_expr env anc c;
        List.iter (check_instr env anc) body
    | For (_, var, _, fr, body, _) ->
        (match fr with
        | FRExprs (e1, e2) -> check_expr env anc e1; check_expr env anc e2
        | FRType _ -> ());
        let env' = (var, ReadOnly) :: env in
        List.iter (check_instr env' anc) body
    | If (branches, elseb) ->
        List.iter (fun (c, body) ->
            check_expr env anc c;
            List.iter (check_instr env anc) body
        ) branches;
        (match elseb with
        | None -> ()
        | Some b -> List.iter (check_instr env anc) b)
    | Case (e, alts) ->
        check_expr env anc e;
        List.iter (fun (choices, body) ->
            List.iter (fun c ->
            match c with
            | ChoiceExpr e -> check_expr env anc e
            | ChoiceRange (a, b) -> check_expr env anc a; check_expr env anc b
            | ChoiceOthers -> ()
            ) choices;
            List.iter (check_instr env anc) body
        ) alts

let check_typ env anc  t =
            match t with
            | TypName _ -> ()
            | TypRange (_, lo, hi) ->
                check_expr env anc lo;
                check_expr env anc hi

let rec check_decls env anc decls =
    List.iter (fun d ->
        match d with
        | DeclVar (_, _, typ_opt, Some e) -> check_expr env anc e ;
                                        Option.iter (check_typ env anc ) typ_opt
        
        | DeclType (_, lo, hi) ->
            check_expr env anc lo;
            check_expr env anc hi
        | DeclSubtype (_,typ) -> check_typ env anc typ
        
        | DeclRename (_,typ,_) -> check_typ env anc typ 
        
        | DefProc (DeclProc (name, params_opt), (sub_decls, body, _))
        
        | DefFunc (DeclFunc (name, params_opt, _), (sub_decls, body, _)) ->
            let sub_env =
                params_to_env (params_or_empty params_opt)
                @ collect_decls sub_decls
                @ env
            in
            let sub_anc = anc @ [name] in
            check_decls sub_env sub_anc sub_decls;
            List.iter (check_instr sub_env sub_anc) body
        | _ -> ()
    ) decls


let check_modes f =
    error_count := 0;
    let top_env = collect_decls [f] in
    check_decls top_env [] [f];
    !error_count = 0

