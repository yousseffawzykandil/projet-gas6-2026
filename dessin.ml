open Ast

exception Erreur_execution of string

let env : (string, int option) Hashtbl.t list ref =
  ref [Hashtbl.create 16]

let nouvelle_portee () =
  env := Hashtbl.create 8 :: !env

let fermer_portee () =
  match !env with
  | _ :: reste -> env := reste
  | [] -> failwith "fermer_portee : pile vide"

let rec chercher_dans_portees scopes nom =
  match scopes with
  | [] -> None
  | s :: reste ->
      match Hashtbl.find_opt s nom with
      | Some v -> Some (s, v)
      | None -> chercher_dans_portees reste nom

let lire_var nom =
  match chercher_dans_portees !env nom with
  | None -> raise (Erreur_execution (Printf.sprintf "variable non declaree : %s" nom))
  | Some (_, None) -> raise (Erreur_execution (Printf.sprintf "variable non initialisee : %s" nom))
  | Some (_, Some v) -> v

let declarer_var nom valeur =
  match !env with
  | [] -> failwith "declarer_var : pas de portee"
  | portee_actuelle :: _ ->
      if Hashtbl.mem portee_actuelle nom then
        raise (Erreur_execution (Printf.sprintf "variable deja declaree dans cette portee : %s" nom));
      Hashtbl.add portee_actuelle nom valeur

let affecter_var nom valeur =
  match chercher_dans_portees !env nom with
  | None -> raise (Erreur_execution (Printf.sprintf "affectation a une variable non declaree : %s" nom))
  | Some (portee, _) -> Hashtbl.replace portee nom (Some valeur)

let taille_canevas = 800

type etat = {
  mutable x : float;
  mutable y : float;
  mutable angle : float;
  mutable pinceau_baisse : bool;
  mutable couleur : int;
  mutable largeur : int;
}

let etat_initial () = {
  x = float_of_int (taille_canevas / 2);
  y = float_of_int (taille_canevas / 2);
  angle = 0.0;
  pinceau_baisse = false;
  couleur = Graphics.black;
  largeur = 1;
}

let couleur_vers_int = function
  | Noir -> Graphics.black
  | Rouge -> Graphics.red
  | Bleu -> Graphics.blue
  | Vert -> Graphics.green
  | Jaune -> Graphics.yellow
  | Hex h -> h

let verifier_canevas x y =
  if x < 0.0 || x > float_of_int taille_canevas || y < 0.0 || y > float_of_int taille_canevas then
    raise (Erreur_execution (Printf.sprintf "le curseur sort du canevas (x=%.1f, y=%.1f)" x y))

let avancer etat distance =
  let rad = (etat.angle -. 90.0) *. (Float.pi /. 180.0) in
  let nx = etat.x +. distance *. cos rad in
  let ny = etat.y -. distance *. sin rad in
  verifier_canevas nx ny;
  if etat.pinceau_baisse then begin
    Graphics.set_color etat.couleur;
    Graphics.set_line_width etat.largeur;
    Graphics.moveto (int_of_float etat.x) (int_of_float etat.y);
    Graphics.lineto (int_of_float nx) (int_of_float ny)
  end;
  etat.x <- nx;
  etat.y <- ny

let rec evaluer_expr = function
  | Nombre n -> n
  | Variable x -> lire_var x
  | OpBinaire (op, e1, e2) ->
      let v1 = evaluer_expr e1 in
      let v2 = evaluer_expr e2 in
      match op with
      | Plus -> v1 + v2
      | Moins -> v1 - v2
      | Mult -> v1 * v2
      | Divise -> if v2 = 0 then raise (Erreur_execution "division par zero") else v1 / v2

let rec evaluer_cond = function
  | Bool b -> b
  | Non c -> not (evaluer_cond c)
  | Et (c1, c2) -> evaluer_cond c1 && evaluer_cond c2
  | Ou (c1, c2) -> evaluer_cond c1 || evaluer_cond c2
  | Comparaison (op, e1, e2) ->
      let v1 = evaluer_expr e1 in
      let v2 = evaluer_expr e2 in
      match op with
      | Egal -> v1 = v2
      | Different -> v1 <> v2
      | Inf -> v1 < v2
      | InfEgal -> v1 <= v2
      | Sup -> v1 > v2
      | SupEgal -> v1 >= v2

let rec executer_instruction etat = function
  | BaisserPinceau -> etat.pinceau_baisse <- true
  | LeverPinceau -> etat.pinceau_baisse <- false
  | Avancer e -> avancer etat (float_of_int (evaluer_expr e))
  | Tourner e -> etat.angle <- etat.angle +. float_of_int (evaluer_expr e)
  | CouleurPinceau c -> etat.couleur <- couleur_vers_int c
  | LargeurPinceau e ->
      let l = evaluer_expr e in
      if l < 1 then raise (Erreur_execution "largeur de pinceau < 1");
      etat.largeur <- l
  | DeclVar (x, None) -> declarer_var x None
  | DeclVar (x, Some e) -> declarer_var x (Some (evaluer_expr e))
  | Affectation (x, e) -> affecter_var x (evaluer_expr e)
  | Si (c, i_alors, opt_sinon) ->
      if evaluer_cond c then executer_instruction etat i_alors
      else (match opt_sinon with Some i_sinon -> executer_instruction etat i_sinon | None -> ())
  | TantQue (c, i) ->
      while evaluer_cond c do executer_instruction etat i done
  | Repeter (e, i) ->
      let n = evaluer_expr e in
      for _ = 1 to n do executer_instruction etat i done
  | Bloc instrs ->
      nouvelle_portee ();
      (try
        List.iter (executer_instruction etat) instrs;
        fermer_portee ()
      with e -> fermer_portee (); raise e)

let lire_position lexbuf =
  let pos = lexbuf.Lexing.lex_curr_p in
  Printf.sprintf "Ligne %d, col %d" pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1)

let analyser_fichier nom =
  let ic = open_in nom in
  let lexbuf = Lexing.from_channel ic in
  try
    let prog = Parser.programme Lexer.lire_token lexbuf in
    close_in ic; prog
  with
  | Lexer.Erreur_lexicale msg -> Printf.eprintf "Erreur lexicale (%s) : %s\n" (lire_position lexbuf) msg; exit 1
  | Parser.Error -> Printf.eprintf "Erreur syntaxique (%s)\n" (lire_position lexbuf); exit 1

let () =
  if Array.length Sys.argv < 2 then exit 1;
  let prog = analyser_fichier Sys.argv.(1) in
  Graphics.open_graph (Printf.sprintf " %dx%d" taille_canevas taille_canevas);
  let etat = etat_initial () in
  (try List.iter (executer_instruction etat) prog
   with Erreur_execution m -> Printf.eprintf "Erreur : %s\n" m; Graphics.close_graph (); exit 1);
  ignore (Graphics.wait_next_event [Graphics.Button_down; Graphics.Key_pressed]);
  Graphics.close_graph ()