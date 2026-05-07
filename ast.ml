type expr = 
    | Nombre of int
    | Variable of string
    | OpBinaire of operateur*expr*expr

and operateur = Plus | Moins | Mult | Divise

type condition =
    | Bool of bool
    | Comparaison of comparateur * expr * expr
    | Et of cond * cond
    | Ou of cond * cond
    | Non of cond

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
    | Si of cond * instruction * instruction option
    | TantQue of cond * instruction
    | Repeter of expr * instruction
    | Bloc of instruction list

type programme = instruction list