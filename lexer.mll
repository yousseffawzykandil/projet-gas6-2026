{
  open Parser

  exception Erreur_lexicale of string
}

let chiffre = ['0'-'9']
let entier  = chiffre+
let blanc   = [' ' '\t' '\r']

rule lire_token = parse
  | blanc+           { lire_token lexbuf }
  | '\n'             { Lexing.new_line lexbuf; lire_token lexbuf }
  | entier as n      { NOMBRE (int_of_string n) }
  | ';'              { POINT_VIRGULE }
  | '+'              { PLUS }
  | '-'              { MOINS }
  | '*'              { FOIS }
  | '/'              { DIV }
  | '('              { PAR_OUVR }
  | ')'              { PAR_FERM }
  | "BaisserPinceau" { BAISSER_PINCEAU }
  | "LeverPinceau"   { LEVER_PINCEAU }
  | "Avancer"        { AVANCER }
  | "Tourner"        { TOURNER }
  | eof              { FIN_FICHIER }
  | _ as c           {
      raise (Erreur_lexicale
        (Printf.sprintf "caractere inattendu '%c'" c))
    }