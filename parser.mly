%{
  open Ast
%}

%token <int> NOMBRE
%token BAISSER_PINCEAU LEVER_PINCEAU AVANCER TOURNER
%token POINT_VIRGULE
%token PLUS MOINS FOIS DIV
%token PAR_OUVR PAR_FERM
%token FIN_FICHIER
/*Priorites*/
%left PLUS MOINS
%left FOIS DIV

%start <Ast.programme> programme

%%

programme:
  | b = bloc FIN_FICHIER{b}

bloc:
  | {[]}
  | i = instruction POINT_VIRGULE r = bloc{i :: r}

instruction:
  | BAISSER_PINCEAU{BaisserPinceau}
  | LEVER_PINCEAU{LeverPinceau}
  | AVANCER e = expression{Avancer e}
  | TOURNER e = expression{Tourner e} 

expression:
  | n = NOMBRE{Nombre n}
  | PAR_OUVR e = expression PAR_FERM{e}
  | e1 = expression PLUS e2 = expression{OpBinaire(Plus, e1, e2)}
  | e1 = expression MOINS e2 = expression{OpBinaire(Moins, e1, e2)}
  | e1 = expression FOIS e2 = expression{OpBinaire(Mult, e1, e2)}
  | e1 = expression DIV e2 = expression{OpBinaire(Divise, e1, e2)}