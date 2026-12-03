(* main.ml *)
(* usage : little_ada fichier.ada*)
(*  Codes de retour :*)
(*    0  : tout est OK *)
(*    1  : erreur d'ouverture / d'arguments *)
(*    2  : erreur lexicale *)
(*    3  : erreur syntaxique *)
(*    4  : erreur de modes *)
(*    5  : erreur de portée *)
(*    6  : erreur de type *)


let () =
  (* expect exactly one arg: the source file *)
  if Array.length Sys.argv <> 2 then begin
    Printf.eprintf "usage: %s fichier.ada\n" Sys.argv.(0);
    exit 1
  end;

  let fname = Sys.argv.(1) in
  let ic =
    try open_in fname
    with Sys_error m ->
      Printf.eprintf "%s : %s\n" fname m;
      exit 1
  in
  let lb = Lexing.from_channel ic in

  (* parse first, nothing else makes sense without an AST *)
  let ast =
    try Parser.file Lexer.token lb
    with
    | Lexer.Lexical_error m ->
        Printf.eprintf "Erreur lexicale : %s\n" m;
        close_in ic; exit 2
    | Parsing.Parse_error ->
        prerr_endline "Erreur de syntaxe";
        close_in ic; exit 3
  in
  close_in ic;

  (* Q3 *)
  Print_consts.print_consts ast;

  (* run all 3 semantic checks even on failure so the user sees
     every diagnostic, but keep the 1st error for the return code *)
  let rc = ref 0 in
  if not (Check_modes.check_modes ast) then rc := 4;
  if not (Check_scope.check_scope ast) && !rc = 0 then rc := 5;
  if not (Check_types.check_types ast) && !rc = 0 then rc := 6;
  exit !rc


