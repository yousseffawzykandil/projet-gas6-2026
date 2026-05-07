type operateur = Plus | Moins | Mult | Divise

type expr = 
    | Nombre of int
    | Variable of string
    | OpBinaire of operateur * expr * expr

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

type programme = instruction list