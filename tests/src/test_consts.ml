let () =
  if Array.length Sys.argv < 2 then begin
    Printf.eprintf "Usage: %s <fichier.ada>\n" Sys.argv.(0);
    exit 1
  end;
  let filename = Sys.argv.(1) in
  let ic = open_in filename in
  let lexbuf = Lexing.from_channel ic in
  try
    let ast = Parser.file Lexer.token lexbuf in
    close_in ic;
    Ast.print_consts ast
  with e ->
    close_in_noerr ic;
    Printf.eprintf "Erreur dans %s : %s\n" filename (Printexc.to_string e);
    exit 1