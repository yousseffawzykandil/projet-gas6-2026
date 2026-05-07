open Ast

exception Erreur_execution of string

let taille_canevas = 800

(* État du curseur : position, direction, et si le pinceau dessine. *)
type etat = {
  mutable x : float;
  mutable y : float;
  mutable angle : float;
  mutable pinceau_baisse : bool;
}

let etat_initial () = {
  x = float_of_int (taille_canevas / 2);
  y = float_of_int (taille_canevas / 2);
  angle = 0.0;
  pinceau_baisse = false;
}

(* Vérifie qu'on ne sort pas du canevas 800x800. *)
let verifier_canevas x y =
  if x < 0.0 || x > float_of_int taille_canevas
  || y < 0.0 || y > float_of_int taille_canevas then
    raise (Erreur_execution
      (Printf.sprintf "le curseur sort du canevas (x=%.1f, y=%.1f)" x y))

(* Avance dans la direction actuelle. Dessine si le pinceau est baissé. *)
let avancer etat distance =
  let rad = (etat.angle -. 90.0) *. (Float.pi /. 180.0) in
  let dx = distance *. cos rad in
  let dy = -. distance *. sin rad in
  let nx = etat.x +. dx in
  let ny = etat.y +. dy in
  verifier_canevas nx ny;
  if etat.pinceau_baisse then begin
    Graphics.moveto (int_of_float etat.x) (int_of_float etat.y);
    Graphics.lineto (int_of_float nx) (int_of_float ny)
  end;
  etat.x <- nx;
  etat.y <- ny

(* Calcule la valeur d'une expression arithmétique. *)
let rec evaluer_expr = function
  | Nombre n -> n
  | OpBinaire (op, e1, e2) ->
      let v1 = evaluer_expr e1 in
      let v2 = evaluer_expr e2 in
      match op with
      | Plus   -> v1 + v2
      | Moins  -> v1 - v2
      | Mult   -> v1 * v2
      | Divise ->
          if v2 = 0 then raise (Erreur_execution "division par zero")
          else v1 / v2

(* Exécute une instruction. *)
let executer_instruction etat = function
  | BaisserPinceau -> etat.pinceau_baisse <- true
  | LeverPinceau   -> etat.pinceau_baisse <- false
  | Avancer e      -> avancer etat (float_of_int (evaluer_expr e))
  | Tourner e      -> etat.angle <- etat.angle +. float_of_int (evaluer_expr e)
  | CouleurPinceau _ -> ()
  | LargeurPinceau _ -> ()

(*Fonctions utilitaires fournies*)
let lire_position lexbuf =
  let pos = lexbuf.Lexing.lex_curr_p in
  Printf.sprintf "Ligne %d, colonne %d" 
    pos.Lexing.pos_lnum (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1)

let analyser_fichier nom_fichier =
  let ic = open_in nom_fichier in
  let lexbuf = Lexing.from_channel ic in
  try
    let prog = Parser.programme Lexer.lire_token lexbuf in
    close_in ic;
    prog
  with
  | Lexer.Erreur_lexicale msg ->
      Printf.eprintf "Erreur lexicale (%s) : %s\n" (lire_position lexbuf) msg;
      exit 1
  | Parser.Error ->
      Printf.eprintf "Erreur syntaxique (%s)\n" (lire_position lexbuf);
      exit 1

(* --- Point d'entrée principal --- *)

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