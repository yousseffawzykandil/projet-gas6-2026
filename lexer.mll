{
  open Parser

  exception Erreur_lexicale of string

  let est_code_hex s =
    String.length s = 6
    && String.for_all (fun c ->
         (c >= '0' && c <= '9')
      || (c >= 'A' && c <= 'F')
      || (c >= 'a' && c <= 'f')) s
}

let chiffre = ['0'-'9']
let lettre = ['a'-'z' 'A'-'Z']
let alphanum = lettre | chiffre
let entier = chiffre+
let ident = lettre alphanum*
let blanc = [' ' '\t' '\r']

rule lire_token = parse
  | blanc+ { lire_token lexbuf }
  | '\n' { Lexing.new_line lexbuf; lire_token lexbuf }
  | entier as n { NOMBRE (int_of_string n) }
  | ';' { POINT_VIRGULE }
  | '+' { PLUS }
  | '-' { MOINS }
  | '*' { FOIS }
  | '/' { DIV }
  | '(' { PAR_OUVR }
  | ')' { PAR_FERM }
  | "==" { EGAL_EGAL }
  | "!=" { DIFFERENT }
  | "<=" { INF_EGAL }
  | ">=" { SUP_EGAL }
  | '<'  { INF }
  | '>'  { SUP }
  | "&&" { ET }
  | "||" { OU }
  | '!'  { NON }
  | '=' { EGAL }
  | "BaisserPinceau" { BAISSER_PINCEAU }
  | "LeverPinceau" { LEVER_PINCEAU }
  | "Avancer" { AVANCER }
  | "Tourner" { TOURNER }
  | "CouleurPinceau" { COULEUR_PINCEAU }
  | "LargeurPinceau" { LARGEUR_PINCEAU }
  | "Var" { VAR }
  | "Si" { SI }
  | "Alors" { ALORS }
  | "Sinon" { SINON }
  | "Tant" { TANT }
  | "que" { QUE }
  | "Faire" { FAIRE }
  | "Repeter" { REPETER }
  | "Fois" { FOIS_KW }
  | "Debut" { DEBUT }
  | "Fin" { FIN }
  | "vrai" { VRAI }
  | "faux" { FAUX }
  | "noir" { COULEUR_NOIR }
  | "rouge" { COULEUR_ROUGE }
  | "bleu" { COULEUR_BLEU }
  | "vert" { COULEUR_VERT }
  | "jaune" { COULEUR_JAUNE }

  | ident as s {
      if est_code_hex s then HEXCODE (int_of_string ("0x" ^ s))
      else IDENT s
    }

  | eof { FIN_FICHIER }
  | _ as c {
      raise (Erreur_lexicale
        (Printf.sprintf "caractere inattendu '%c'" c))
    }