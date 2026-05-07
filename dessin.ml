open Ast

exception Erreur_execution of string

let taille_canevas = 800

(* Etat du curseur : position, direction, et si le pinceau dessine. *)
type etat = {
  mutable x : float;
  mutable y : float;
  mutable angle : float;
  mutable pinceau_baisse : bool;
  mutable couleur : int;
  mutable largeur : int;
}

let etat_initial () = {
  x = float_of_int (taille_canevas/2);
  y = float_of_int (taille_canevas/2);
  angle = 0.0;
  pinceau_baisse = false;
  couleur = 0x000000;
  largeur = 1;
}

(* Verifie qu'on ne sort pas du canevas 800x800. *)
let verifier_canevas x y =
  if x < 0.0 || x > float_of_int taille_canevas
  || y < 0.0 || y > float_of_int taille_canevas then
    raise (Erreur_execution
      (Printf.sprintf "le curseur sort du canevas (x=%.1f, y=%.1f)" x y))

(* Avance dans la direction actuelle. Dessine si le pinceau est baisse. *)
let avancer etat distance =
  let rad = (etat.angle -. 90.0) *. (Float.pi /. 180.0) in
  let dx = distance *. cos rad in
  let dy = -. distance *. sin rad in
  let nx = etat.x +. dx in
  let ny = etat.y +. dy in
  verifier_canevas nx ny;
  if etat.pinceau_baisse then begin
    Graphics.set_color etat.couleur;
    Graphics.set_line_width etat.largeur;
    Graphics.moveto (int_of_float etat.x) (int_of_float etat.y);
    Graphics.lineto (int_of_float nx) (int_of_float ny)
  end;
  etat.x <- nx;
  etat.y <- ny

(* Calcule la valeur d'une expression arithmetique. *)
let rec evaluer_expr = function
  | Nombre n -> n
  | OpBinaire (op, e1, e2) ->
      let v1 = evaluer_expr e1 in
      let v2 = evaluer_expr e2 in
      match op with
      | Plus -> v1 + v2
      | Moins -> v1 - v2
      | Mult -> v1 * v2
      | Divise ->
          if v2 = 0 then raise (Erreur_execution "division par zero")
          else v1 / v2

let couleur_vers_int = function
  | Noir -> 0x000000
  | Rouge -> 0xFF0000
  | Bleu -> 0x0000FF
  | Vert -> 0x00FF00
  | Jaune -> 0xFFFF00
  | Hex h -> h

(* Execute une instruction. *)
let executer_instruction etat = function
  | BaisserPinceau -> etat.pinceau_baisse <- true
  | LeverPinceau   -> etat.pinceau_baisse <- false
  | Avancer e      -> avancer etat (float_of_int (evaluer_expr e))
  | Tourner e      -> etat.angle <- etat.angle +. float_of_int (evaluer_expr e)
  | CouleurPinceau c -> etat.couleur <- couleur_vers_int c
  | LargeurPinceau e ->
      let l = evaluer_expr e in
      if l < 1 then raise (Erreur_execution "largeur de pinceau < 1");
      etat.largeur <- l

let lire_position lexbuf =
  let pos = Lexing.lexeme_start_p lexbuf in
  Printf.sprintf "ligne %d, colonne %d"
    pos.pos_lnum
    (pos.pos_cnum - pos.pos_bol + 1)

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
  Graphics.open_graph (Printf.sprintf " %dx%d" taille_canevas taille_canevas);
  Graphics.set_window_title "GAS6 - Interpreteur de dessin 2D";
  let etat = etat_initial () in
  (try List.iter (executer_instruction etat) prog
   with Erreur_execution message ->
     Printf.eprintf "Erreur d'execution : %s\n" message;
     Graphics.close_graph ();
     exit 1);
  ignore (Graphics.wait_next_event
    [Graphics.Button_down; Graphics.Key_pressed]);
  Graphics.close_graph ()