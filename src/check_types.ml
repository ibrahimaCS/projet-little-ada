(* check_types.ml - strong typing *)
(* type T is range .. -> new type ; subtype -> alias *)
(* range bounds are not checked at runtime, warning if we can tell *)

open Ast

let error_count = ref 0

(* type error: counts and prints *)
let error msg =
  incr error_count;
  Printf.eprintf "Erreur de type : %s\n" msg

(* soft diagnostic, does not count as an error *)
let warning msg =
  Printf.eprintf "Avertissement : %s\n" msg


let t_int   = "integer"
let t_float = "float"
let t_bool  = "boolean"
let t_char  = "character"
let t_univ_int  = "_universal_integer_"
let t_univ_real = "_universal_real_"
(* what we store in the env for each name *)
type entry =
  | EVar of string          (* variable, const, param: its type *)
  | EType                   (* type created by "type T is ..." *)
  | ESubtype of string      (* alias "subtype S is T" -> keeps target *)
  | EFunc of string         (* function: return type *)
  | EProc


(* env lookup, last component of the qualified id *)
let lookup env q =
  match List.rev q with
  | [] -> None
  | last :: _ -> List.assoc_opt last env

(* follows aliases down to the actual type *)
let rec canon_of_qualid env q =
  match List.rev q with
  | [] -> ""
  | last :: _ ->
      (match lookup env q with
        | Some EType -> last
        | Some (ESubtype target) -> canon_of_qualid env [target]
        | _ -> last)

(* canon type of a type expression *)
let canon_of_typ env t =
  match t with
  | TypName q -> canon_of_qualid env q
  | TypRange (q, _, _) -> canon_of_qualid env q

(* strong typing: strict equality, except t_univ *)
let same_type a b =
  if a = "" || b = "" then false
  else if a = b then true
  (* universal_integer : compatible avec tout sauf bool et char *)
  else if a = t_univ_int && b <> t_bool && b <> t_char then true
  else if b = t_univ_int && a <> t_bool && a <> t_char then true
  (* universal_real : compatible uniquement avec float *)
  else if a = t_univ_real && b = t_float then true
  else if b = t_univ_real && a = t_float then true
  else false


(* only used in error messages *)
let string_of_binop = function
  | Plus -> "+"
  | Minus -> "-"
  | Times -> "*"
  | Div -> "/"
  | Pow -> "**"
  | Mod -> "mod"
  | Rem -> "rem"
  | Eq -> "="
  | Neq -> "/="
  | Lte -> "<="
  | Gte -> ">="
  | Lt -> "<"
  | Gt -> ">"
  | And -> "and"
  | Or -> "or"
  | Xor -> "xor"
  | AndThen -> "and then"
  | OrElse -> "or else"


(* returns the type of an expression, and checks on the way *)
let rec type_of_expr env e =
  match e with
  | Cte (Entier _) -> t_univ_int
  | Cte (Double _) -> t_univ_real
  | Cte (Chaine _) -> t_char
  | Id q -> type_of_lookup env q
  | Unop (Not, e1) ->
      let t = type_of_expr env e1 in
      if not (same_type t t_bool) then
        error "opérande de « not » doit être Boolean";
      t_bool
  | Unop (Negative, e1) ->
      let t = type_of_expr env e1 in
      if not (same_type t t_int) && not (same_type t t_float) then
        error "opérande de « - » doit être numérique";
      t
  | Unop (Abs, e1) ->
      let t = type_of_expr env e1 in
      if not (same_type t t_int) && not (same_type t t_float) then
        error "opérande de « abs » doit être numérique";
      t
  | Binop (a, op, b) -> type_of_binop env op a b
  | Call (q, args) -> type_of_call env q args


(* resolves an id to its type *)
and type_of_lookup env q =
  match lookup env q with
  | None -> ""
  | Some (EVar t) -> t
  | Some (EFunc ret) -> ret
  | Some EProc ->
      error (Printf.sprintf "%s est une procédure (pas une valeur)"
              (String.concat "." q));
      ""
  | Some EType
  | Some (ESubtype _) -> canon_of_qualid env q


(* binop typing : arith, compare or boolean depending on op *)
and type_of_binop env op a b =
  let ta = type_of_expr env a in
  let tb = type_of_expr env b in
  match op with
  | Plus | Minus | Times | Div | Mod | Rem | Pow ->
      if not (same_type ta tb) then
        error (Printf.sprintf "opérandes incompatibles pour %s"
                (string_of_binop op));
      if same_type ta t_bool || same_type tb t_bool then
        error "opérateur arithmétique sur Boolean interdit";
      (* if one side is universal, keep the concrete one *)
      if ta = t_univ_int || ta = t_univ_real then tb
      else ta
      else ta
  | Eq | Neq | Lt | Lte | Gt | Gte ->
      if not (same_type ta tb) then
        error "comparaison entre types incompatibles";
      t_bool
  | And | Or | Xor | AndThen | OrElse ->
      if not (same_type ta t_bool) then
        error "opérateur booléen attend du Boolean à gauche";
      if not (same_type tb t_bool) then
        error "opérateur booléen attend du Boolean à droite";
      t_bool


(* a call may be a function, a proc (bad), or a type conversion *)
and type_of_call env q args =
  match lookup env q with
  | None ->
      List.iter (fun a -> ignore (type_of_expr env a)) args;
      ""
  | Some (EFunc ret) ->
      List.iter (fun a -> ignore (type_of_expr env a)) args;
      ret
  | Some EProc ->
      error (Printf.sprintf "procédure %s utilisée comme expression"
              (String.concat "." q));
      ""
  | Some EType
  | Some (ESubtype _) ->
      (match args with
        | [a] ->
            ignore (type_of_expr env a);
            canon_of_qualid env q
        | _ ->
            error "conversion de type attend exactement 1 argument";
            "")
  | Some (EVar _) ->
      List.iter (fun a -> ignore (type_of_expr env a)) args;
      ""


(* lhs type must match rhs type *)
let check_assign env q e =
  let tt =
    match lookup env q with
    | Some (EVar t) -> t
    | Some (EFunc ret) -> ret
    | _ -> ""
  in
  let te = type_of_expr env e in
  if not (same_type tt te) then
    error (Printf.sprintf "incompatibilité de types dans l'affectation de %s"
            (String.concat "." q))

(* tiny helper on param list option *)
let params_or_empty p =
  match p with
  | None -> []
  | Some ps -> ps


(* turns params into env entries with their declared type *)
let rec params_to_env env params =
  match params with
  | [] -> []
  | Param (ns, _, ty_q) :: rest ->
      let ty = canon_of_qualid env ty_q in
      List.map (fun n -> (n, EVar ty)) ns @ params_to_env env rest


(* 1st pass: register types and aliases, needed by other decls *)
let collect_types_env base_env decls =
  List.fold_left (fun acc d ->
    match d with
    | DeclType (name, _, _) ->
        (name, EType) :: acc
    | DeclSubtype (name, t) ->
        let base_t = canon_of_typ acc t in
        (name, ESubtype base_t) :: acc
    | _ -> acc
  ) base_env decls


(* 2nd pass: register variables, renames, proc, func *)
let collect_decls_env base_env decls =
  let env_with_types = collect_types_env base_env decls in
  List.fold_left (fun acc d ->
    match d with
    | DeclVar (names, _, ty_opt, init_opt) ->
        let ty = match ty_opt with
          | None ->
              (match init_opt with
                | Some e -> type_of_expr acc e
                | None -> "")
          | Some t -> canon_of_typ acc t
        in
        List.map (fun n -> (n, EVar ty)) names @ acc
    | DeclRename (ns, t, _) ->
        let ty = canon_of_typ acc t in
        List.map (fun n -> (n, EVar ty)) ns @ acc
    | DeclProc (name, _)
    | DefProc (DeclProc (name, _), _) ->
        (name, EProc) :: acc
    | DeclFunc (name, _, ret)
    | DefFunc (DeclFunc (name, _, ret), _) ->
        let ret_ty = canon_of_qualid acc ret in
        (name, EFunc ret_ty) :: acc
    | _ -> acc
  ) env_with_types decls


(* small static eval, used to warn on out-of-range constant inits *)
let try_eval e =
  match e with
  | Cte (Entier v) -> Some (float_of_int v)
  | Cte (Double v) -> Some v
  | Unop (Negative, Cte (Entier v)) -> Some (float_of_int (-v))
  | Unop (Negative, Cte (Double v)) -> Some (-. v)
  | _ -> None

(* warning when a constant init falls outside its range type *)
let warn_if_range_violation init_opt ty =
  match ty, init_opt with
  | TypRange (_, lo_e, hi_e), Some init_e ->
        (match try_eval lo_e, try_eval hi_e, try_eval init_e with
        | Some lo, Some hi, Some v when v < lo || v > hi ->
            warning (Printf.sprintf "valeur %g hors du domaine [%g..%g]" v lo hi)
        | _ -> ())
  | _ -> ()


(* checks types inside an instruction *)
let rec check_instr env i =
  match i with
  | Null | Label _ | Goto _ -> ()
  | Assign (q, e) -> check_assign env q e
  | ProcCall (_, args) ->
      List.iter (fun a -> ignore (type_of_expr env a)) args
  | Loop (_, body, _) ->
      List.iter (check_instr env) body
  | While (_, c, body, _) ->
      let tc = type_of_expr env c in
      if not (same_type tc t_bool) then
        error "la condition « while » doit être Boolean";
      List.iter (check_instr env) body
  | For (_, var, _, fr, body, _) ->
      let iter_ty = match fr with
        | FRExprs (e1, e2) ->
            let t1 = type_of_expr env e1 in
            let t2 = type_of_expr env e2 in
            if not (same_type t1 t2) then
              error "bornes incompatibles dans la boucle « for »";
            if t1 <> "" then t1 else t2
        | FRType t -> canon_of_typ env t
      in
      let env' = (var, EVar iter_ty) :: env in
      List.iter (check_instr env') body
  | If (branches, elseb) ->
      List.iter (fun (c, body) ->
        let tc = type_of_expr env c in
        if not (same_type tc t_bool) then
          error "la condition « if » doit être Boolean";
        List.iter (check_instr env) body
      ) branches;
      (match elseb with
        | None -> ()
        | Some b -> List.iter (check_instr env) b)
  | Case (e, alts) ->
      let te = type_of_expr env e in
      List.iter (fun (choices, body) ->
        List.iter (fun c ->
          match c with
          | ChoiceExpr ce ->
              let tc = type_of_expr env ce in
              if not (same_type te tc) then
                error "choix incompatible avec l'expression du « case »"
          | ChoiceRange (a, b) ->
              let ta = type_of_expr env a in
              let tb = type_of_expr env b in
              if not (same_type te ta) || not (same_type te tb) then
                error "intervalle incompatible avec l'expression du « case »"
          | ChoiceOthers -> ()
        ) choices;
        List.iter (check_instr env) body
      ) alts
  | Exit (_, None) | Return None -> ()
  | Exit (_, Some e) ->
      let t = type_of_expr env e in
      if not (same_type t t_bool) then
        error "condition « when » doit être Boolean"
  | Return (Some e) ->
      ignore (type_of_expr env e)


(* checks a decl, opens a sub-scope for DefProc / DefFunc *)
let rec check_decl env d =
  match d with
  | DeclVar (names, _, ty_opt, init_opt) ->
        (match init_opt, ty_opt with
        | Some e, Some t ->
            let te = type_of_expr env e in
            let tt = canon_of_typ env t in
            if not (same_type tt te) then
              error (Printf.sprintf
                        "incompatibilité de types à l'initialisation de %s"
                        (String.concat ", " names));
            warn_if_range_violation init_opt t
        | Some e, None ->
            ignore (type_of_expr env e)
        | _ -> ())
  | DeclType (_, lo, hi) ->
      let tlo = type_of_expr env lo in
      let thi = type_of_expr env hi in
      if not (same_type tlo thi) then
        error "bornes incompatibles dans la déclaration de type"
  | DefProc (DeclProc (name, params_opt), (decls, body, _)) ->
      let ps = params_or_empty params_opt in
      let env_params = params_to_env env ps in
      let sub_env =
        collect_decls_env ((name, EProc) :: env_params @ env) decls
      in
      check_body sub_env decls body
  | DefFunc (DeclFunc (name, params_opt, ret), (decls, body, _)) ->
      let ps = params_or_empty params_opt in
      let ret_ty = canon_of_qualid env ret in
      let env_params = params_to_env env ps in
      let sub_env =
        collect_decls_env ((name, EFunc ret_ty) :: env_params @ env) decls
      in
      check_body sub_env decls body
  | _ -> ()

(* local decls first, then instructions *)
and check_body env decls body =
  List.iter (check_decl env) decls;
  List.iter (check_instr env) body


(* entry point *)
let check_types f =
  error_count := 0;
  let base_env = [
    (t_int, EType);
    (t_float, EType);
    (t_bool, EType);
    (t_char, EType);
    ("true", EVar t_bool);
    ("false", EVar t_bool);
  ] in
  let top_env = collect_decls_env base_env [f] in
  check_decl top_env f;
  !error_count = 0

