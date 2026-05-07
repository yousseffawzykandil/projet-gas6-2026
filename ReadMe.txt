PROJET GAS6 - INTERPRÉTEUR DE DESSIN OCAML
FALHA Mohamad & KANDIL Youssef Fawzy

PRÉSENTATION
Ce projet est un interpréteur pour un langage de dessin simple. Il permet de tracer des formes (lignes, polygones, spirales) en gérant des variables, des boucles et des conditions.

INSTALLATION ET COMPILATION
Il faut avoir OCaml, dune, menhir et la bibliothèque graphics installés sur votre environnement.
Pour compiler, tapez simplement :
    dune build

EXÉCUTION
Pour lancer un exemple (une fenêtre s'ouvrira, cliquez ou appuyez sur une touche pour la fermer) :
    dune exec ./dessin.exe -- exemples/etoile.dessin
    dune exec ./dessin.exe -- exemples/si_sinon.dessin
    dune exec ./dessin.exe -- exemples/spirale.dessin

TRAVAIL RÉALISÉ
Nous avons implémenté l'intégralité des quatre étapes du sujet :
1. Commandes de base (Avancer, Tourner, Pinceau) et calculs mathématiques complets.
2. Gestion des couleurs (constantes et codes hex) et réglage de l'épaisseur du trait.
3. Variables : déclarations, affectations et détection des erreurs d'initialisation.
4. Structures de contrôle : blocs Debut/Fin, boucles Tant que / Repeter, et Si/Alors/Sinon.

RÉPARTITION DU TRAVAIL
- Mohamad : Partie "Front-end" (Analyseur lexical, grammatical, types de l'AST et erreurs de syntaxe).
- Youssef Fawzy : Partie "Back-end" (Logique de l'interpréteur, gestion des portées de variables et rendu graphique).

DÉTAILS TECHNIQUES
- Les priorités d'opérations sont gérées dans le parser avec %left.
- La portée des variables est gérée par une pile de tables de hachage (une nouvelle table à chaque bloc).
- Le problème du "dangling else" est résolu par priorité dans le fichier parser.mly.
