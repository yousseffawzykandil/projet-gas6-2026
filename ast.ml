(*Une expression: soit un nombre soit une operation entre deux expressions. *)
type expr = | Nombre of int | OpBinaire of operateur*expr*expr

and operateur = Plus | Moins | Mult | Divise

(*Les instructions du language pour l'etape 1. *)
type instruction = | BaisserPinceau
    | LeverPinceau
    | Avancer of expr
    | Tourner of expr

(*Un programme est juste une liste d'instructions. *)
type programme = instruction list