%{
  open Ast
%}

%token <int> NOMBRE
%token <int> HEXCODE
%token <string> IDENT
%token BAISSER_PINCEAU LEVER_PINCEAU AVANCER TOURNER
%token COULEUR_PINCEAU LARGEUR_PINCEAU
%token VAR
%token COULEUR_NOIR COULEUR_ROUGE COULEUR_BLEU COULEUR_VERT COULEUR_JAUNE
%token POINT_VIRGULE
%token PLUS MOINS FOIS DIV
%token PAR_OUVR PAR_FERM
%token EGAL
%token FIN_FICHIER

/* Priorités pour les calculs mathématiques */
%left PLUS MOINS
%left FOIS DIV

%start <Ast.programme> programme

%%

programme:
  | b = bloc FIN_FICHIER { b }

bloc:
  | { [] }
  | i = instruction POINT_VIRGULE r = bloc { i :: r }

instruction:
  | BAISSER_PINCEAU { BaisserPinceau }
  | LEVER_PINCEAU { LeverPinceau }
  | AVANCER e = expression { Avancer e }
  | TOURNER e = expression { Tourner e }
  | COULEUR_PINCEAU c = couleur { CouleurPinceau c }
  | LARGEUR_PINCEAU e = expression { LargeurPinceau e }
  | VAR x = IDENT { DeclVar(x, None) }
  | VAR x = IDENT EGAL e = expression { DeclVar(x, Some e) }
  | x = IDENT EGAL e = expression { Affectation(x, e) }

couleur:
  | COULEUR_NOIR { Noir }
  | COULEUR_ROUGE { Rouge }
  | COULEUR_BLEU { Bleu }
  | COULEUR_VERT { Vert }
  | COULEUR_JAUNE { Jaune }
  | h = HEXCODE { Hex h }

expression:
  | n = NOMBRE { Nombre n }
  | x = IDENT { Variable x }
  | PAR_OUVR e = expression PAR_FERM { e }
  | e1 = expression PLUS e2 = expression { OpBinaire(Plus, e1, e2) }
  | e1 = expression MOINS e2 = expression { OpBinaire(Moins, e1, e2) }
  | e1 = expression FOIS e2 = expression { OpBinaire(Mult, e1, e2) }
  | e1 = expression DIV e2 = expression { OpBinaire(Divise, e1, e2) }