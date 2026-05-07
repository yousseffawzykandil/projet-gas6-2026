type expr = 
    | Nombre of int
    | Variable of string
    | OpBinaire of operateur*expr*expr

and operateur = Plus | Moins | Mult | Divise

type condition =
    | Bool of bool
    | Comparaison of comparateur * expr * expr
    | Et of condition * condition
    | Ou of condition * condition
    | Non of condition

and comparateur = Egal | Different | Inf | InfEgal | Sup | SupEgal

type couleur =
    | Noir
    | Rouge
    | Bleu
    | Vert
    | Jaune
    | Hex of int

type instruction =
    | BaisserPinceau
    | LeverPinceau
    | Avancer of expr
    | Tourner of expr
    | CouleurPinceau of couleur
    | LargeurPinceau of expr
    | DeclVar of string * expr option
    | Affectation of string * expr
    | Si of condition * instruction * instruction option
    | TantQue of condition * instruction
    | Repeter of expr * instruction
    | Bloc of instruction list

type programme = instruction list