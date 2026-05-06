(*Recupere le numero de ligne dans les messages d'erreurs*)
let lire_position lexbuf =
  let pos = Lexing.lexeme_start_p lexbuf in
  Printf.sprintf "ligne %d, colonne %d"
    pos.pos_lnum
    (pos.pos_cnum - pos.pos_bol + 1)

(*Lit le fichier et le parse*)
let analyser_fichier nom_fichier =
  let canal = open_in nom_fichier in
  let lexbuf = Lexing.from_channel canal in
  Lexing.set_filename lexbuf nom_fichier;
  try
    let prog = Parser.programme Lexer.lire_token lexbuf in
    close_in canal;
    prog
  with
  | Lexer.Erreur_lexicale message ->
      close_in canal;
      Printf.eprintf "Erreur lexicale (%s) : %s\n"
        (lire_position lexbuf) message;
      exit 1
  | Parser.Error ->
      close_in canal;
      Printf.eprintf "Erreur de syntaxe (%s) pres de \"%s\"\n"
        (lire_position lexbuf) (Lexing.lexeme lexbuf);
      exit 1

let () =
  if Array.length Sys.argv < 2 then begin
    Printf.eprintf "Usage: %s <fichier.dessin>\n" Sys.argv.(0);
    exit 1
  end;
  let prog = analyser_fichier Sys.argv.(1) in
  Printf.printf "Analyse ok: %d instructions trouvees\n"
    (List.length prog);
  Printf.printf "L'interpreteur a ajouter par youssef\n"