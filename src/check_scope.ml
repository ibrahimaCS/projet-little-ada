(* check_scope.ml *)
(* every used name must have been declared *)

open Ast

let error_count = ref 0

(* bump the counter and print *)
let error msg =
  incr error_count;
  Printf.eprintf "Erreur de portée : %s\n" msg


(* gathers every Label l reachable from a block of instructions *)
let rec collect_labels instrs =
  List.fold_left (fun acc i ->
    match i with
    | Label l -> l :: acc
    | Loop (_, body, _)
    | While (_, _, body, _)
    | For (_, _, _, _, body, _) ->
        collect_labels body @ acc
    | If (branches, elseb) ->
        let b_labs =
          List.fold_left (fun a (_, body) -> collect_labels body @ a) [] branches
        in
        let e_labs =
          match elseb with
          | None -> []
          | Some b -> collect_labels b
        in
        e_labs @ b_labs @ acc
    | Case (_, alts) ->
        let a_labs =
          List.fold_left (fun a (_, body) -> collect_labels body @ a) [] alts
        in
        a_labs @ acc
    | _ -> acc
  ) [] instrs


(* names introduced by a block of declarations *)
let rec collect_decl_names decls =
  match decls with
  | [] -> []
  | d :: rest ->
      let names = match d with
        | DeclVar (ids, _, _, _) -> ids
        | DeclType (name, _, _) -> [name]
        | DeclSubtype (name, _) -> [name]
        | DeclRename (ids, _, _) -> ids
        | DeclProc (name, _) -> [name]
        | DeclFunc (name, _, _) -> [name]
        | DefProc (DeclProc (name, _), _) -> [name]
        | DefFunc (DeclFunc (name, _, _), _) -> [name]
        | _ -> []
      in
      names @ collect_decl_names rest


(* formal parameter names *)
let rec params_to_scope params =
  match params with
  | [] -> []
  | Param (names, _, _) :: rest ->
      names @ params_to_scope rest

(* tiny helper on param list option *)
let params_or_empty p =
  match p with
  | None -> []
  | Some ps -> ps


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
    | _ :: xs -> (starts_with sub l) || (aux xs)
  in aux lst


(* a qualified id a.b.c.X is only valid if its prefix [a; b; c]
   matches part of the current nested procedures, from outer to inner *)
let check_qualid env ancestors q =
  if q = [] then
    error "identifiant vide"
  else
    let last = List.nth q (List.length q - 1) in
    let prefix =
      match List.rev q with
      | _ :: rest -> List.rev rest
      | [] -> []
    in
    if prefix <> [] && not(is_sub_seq prefix ancestors) then
      error ("chemin non accessible : " ^ String.concat "." q)
    else if not (List.mem last env) then
      error ("identifiant non déclaré : " ^ String.concat "." q)


(* walks an expression, checking every name it uses *)
let rec check_expr env anc e =
  match e with
  | Cte _ -> ()
  | Id q -> check_qualid env anc q
  | Unop (_, e1) -> check_expr env anc e1
  | Binop (a, _, b) ->
      check_expr env anc a;
      check_expr env anc b
  | Call (q, args) ->
      check_qualid env anc q;
      List.iter (check_expr env anc) args


(* walks a type expression (bounds may contain names) *)
and check_typ env anc t =
  match t with
  | TypName q -> check_qualid env anc q
  | TypRange (q, lo, hi) ->
      check_qualid env anc q;
      check_expr env anc lo;
      check_expr env anc hi


(* a case choice is a value, a range, or others *)
and check_choice env anc c =
  match c with
  | ChoiceExpr e -> check_expr env anc e
  | ChoiceRange (a, b) ->
      check_expr env anc a;
      check_expr env anc b
  | ChoiceOthers -> ()


(* walks an instr ; labels is the goto-target set *)
and check_instr env anc labels i =
  match i with
  | Null | Label _ -> ()
  | Assign (q, e) ->
      check_qualid env anc q;
      check_expr env anc e
  | ProcCall (q, args) ->
      check_qualid env anc q;
      List.iter (check_expr env anc) args
  | Return None | Exit (_, None) -> ()
  | Return (Some e) | Exit (_, Some e) -> check_expr env anc e
  | Goto l ->
      if not (List.mem l labels) then
        error ("étiquette inconnue : " ^ l)
  | Loop (_, body, _) ->
      List.iter (check_instr env anc labels) body
  | While (_, cond, body, _) ->
      check_expr env anc cond;
      List.iter (check_instr env anc labels) body
  | For (_, var, _, fr, body, _) ->
      (* the loop var is only visible inside the body *)
      (match fr with
        | FRExprs (e1, e2) -> check_expr env anc e1; check_expr env anc e2
        | FRType t -> check_typ env anc t);
      let env' = var :: env in
      List.iter (check_instr env' anc labels) body
  | If (branches, elseb) ->
      List.iter (fun (cond, body) ->
        check_expr env anc cond;
        List.iter (check_instr env anc labels) body
      ) branches;
      (match elseb with
        | None -> ()
        | Some b -> List.iter (check_instr env anc labels) b)
  | Case (e, alts) ->
      check_expr env anc e;
      List.iter (fun (choices, body) ->
        List.iter (check_choice env anc) choices;
        List.iter (check_instr env anc labels) body
      ) alts


(* walks a declaration, enters a sub-scope for DefProc / DefFunc *)
and check_decl env anc d =
  match d with
  | DeclVar (_, _, ty_opt, init_opt) ->
        (match ty_opt with
        | None -> ()
        | Some t -> check_typ env anc t);
        (match init_opt with
        | None -> ()
        | Some e -> check_expr env anc e)
  | DeclType (_, lo, hi) ->
      check_expr env anc lo;
      check_expr env anc hi
  | DeclSubtype (_, t) -> check_typ env anc t
  | DeclRename (_, t, q) ->
      check_typ env anc t;
      check_qualid env anc q
  | DeclProc (_, params_opt) ->
      List.iter (fun (Param (_, _, ty)) -> check_qualid env anc ty)
        (params_or_empty params_opt)
  | DeclFunc (_, params_opt, ret) ->
      List.iter (fun (Param (_, _, ty)) -> check_qualid env anc ty)
        (params_or_empty params_opt);
      check_qualid env anc ret
  | DefProc (DeclProc (name, params_opt), (sub_decls, body, _)) ->
      let ps = params_or_empty params_opt in
      List.iter (fun (Param (_, _, ty)) -> check_qualid env anc ty) ps;
      (* local scope = proc name + params + sub-decls + parent scope *)
      let sub_env =
        name :: params_to_scope ps @ collect_decl_names sub_decls @ env
      in
      let sub_anc = anc @ [name] in
      check_decls sub_env sub_anc sub_decls;
      let labels = collect_labels body in
      List.iter (check_instr sub_env sub_anc labels) body
  | DefFunc (DeclFunc (name, params_opt, ret), (sub_decls, body, _)) ->
      let ps = params_or_empty params_opt in
      List.iter (fun (Param (_, _, ty)) -> check_qualid env anc ty) ps;
      check_qualid env anc ret;
      let sub_env =
        name :: params_to_scope ps @ collect_decl_names sub_decls @ env
      in
      let sub_anc = anc @ [name] in
      check_decls sub_env sub_anc sub_decls;
      let labels = collect_labels body in
      List.iter (check_instr sub_env sub_anc labels) body
  | _ -> ()


(* just a fold over check_decl *)
and check_decls env anc decls =
  List.iter (check_decl env anc) decls


(* entry point *)
let check_scope f =
  error_count := 0;
  (* names implicitly visible in every program *)
  let predefined = [
    "integer"; "boolean"; "float";
    "true"; "false";
    "put"; "put_line"; "new_line"
  ] in
  let top_env = collect_decl_names [f] @ predefined in
  check_decls top_env [] [f];
  !error_count = 0

