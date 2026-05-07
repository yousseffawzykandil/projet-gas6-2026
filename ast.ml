(*Une expression: soit un nombre soit une operation entre deux expressions. *)
type expr = | Nombre of int | OpBinaire of operateur*expr*expr

and operateur = Plus | Moins | Mult | Divise

(*Une couleur est soit une constante du language soit un code hex*)
type couleur = 
    | Noir
    | Rouge
    | Bleu
    | Vert
    | Jaune
    | Hex of int


(*Les instructions du language*)
type instruction = | BaisserPinceau
    | LeverPinceau
    | Avancer of expr
    | Tourner of expr
    | CouleurPinceau of couleur 
    | LargeurPinceau of expr


(*Un programme est juste une liste d'instructions.*)
type programme = instruction list