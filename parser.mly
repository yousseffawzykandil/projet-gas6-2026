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
%token SI ALORS SINON TANT QUE FAIRE REPETER FOIS_KW DEBUT FIN
%token VRAI FAUX
%token POINT_VIRGULE
%token PLUS MOINS FOIS DIV
%token PAR_OUVR PAR_FERM
%token EGAL
%token EGAL_EGAL DIFFERENT INF INF_EGAL SUP SUP_EGAL
%token ET OU NON
%token FIN_FICHIER

/*Priorites : du plus faible au plus fort.*/
%left OU
%left ET
%right NON
%left PLUS MOINS
%left FOIS DIV

/*pour gerer if sans else*/
%nonassoc SANS_SINON
%nonassoc SINON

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
  | COULEUR_PINCEAU c = couleur{CouleurPinceau c}
  | LARGEUR_PINCEAU e = expression{LargeurPinceau e}
  | VAR x = IDENT{DeclVar(x, None)}
  | VAR x = IDENT EGAL e = expression{DeclVar(x, Some e)}
  | x = IDENT EGAL e = expression{Affectation(x, e)}
  | SI c = condition ALORS i = instruction %prec SANS_SINON
      {Si(c, i, None)}
  | SI c = condition ALORS i1 = instruction SINON i2 = instruction
      {Si(c, i1, Some i2)}
  | TANT QUE c = condition FAIRE i = instruction
      {TantQue(c, i)}
  | REPETER e = expression FOIS_KW i = instruction
      {Repeter(e, i)}
  | DEBUT b = bloc FIN
      {Bloc b}

couleur:
  | COULEUR_NOIR{Noir}
  | COULEUR_ROUGE{Rouge}
  | COULEUR_BLEU{Bleu}
  | COULEUR_VERT{Vert}
  | COULEUR_JAUNE{Jaune}
  | h = HEXCODE{Hex h}

expression:
  | n = NOMBRE{Nombre n}
  | x = IDENT{Variable x}
  | PAR_OUVR e = expression PAR_FERM{e}
  | e1 = expression PLUS e2 = expression{OpBinaire(Plus, e1, e2)}
  | e1 = expression MOINS e2 = expression{OpBinaire(Moins, e1, e2)}
  | e1 = expression FOIS e2 = expression{OpBinaire(Mult, e1, e2)}
  | e1 = expression DIV e2 = expression{OpBinaire(Divise, e1, e2)}

condition:
  | VRAI{Bool true}
  | FAUX{Bool false}
  | PAR_OUVR c = condition PAR_FERM{c}
  | NON c = condition{Non c}
  | c1 = condition ET c2 = condition{Et(c1, c2)}
  | c1 = condition OU c2 = condition{Ou(c1, c2)}
  | e1 = expression EGAL_EGAL e2 = expression{Comparaison(Egal, e1, e2)}
  | e1 = expression DIFFERENT e2 = expression{Comparaison(Different, e1, e2)}
  | e1 = expression INF e2 = expression{Comparaison(Inf, e1, e2)}
  | e1 = expression INF_EGAL e2 = expression{Comparaison(InfEgal, e1, e2)}
  | e1 = expression SUP e2 = expression{Comparaison(Sup, e1, e2)}
  | e1 = expression SUP_EGAL e2 = expression{Comparaison(SupEgal, e1, e2)}