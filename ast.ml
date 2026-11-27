open Type

(* Interface des arbres abstraits *)
module type Ast =
sig
   type expression
   type instruction
   type fonction
   type programme
end


(* *************************************** *)
(* AST après la phase d'analyse syntaxique *)
(* *************************************** *)
module AstSyntax =
struct

(** Opérateurs unaires de Rat *)
type unaire = Numerateur | Denominateur

(** Opérateurs binaires de Rat *)
type binaire = Fraction | Plus | Mult | Equ | Inf

(** Expressions de Rat *)
type expression =
  (* Appel de fonction représenté par le nom de la fonction et la liste des paramètres réels *)
  | AppelFonction of string * expression list
  (* Accès à un identifiant représenté par son nom *)
  | Ident of string
  (* Booléen *)
  | Booleen of bool
  (* Entier *)
  | Entier of int
  (* Opération unaire représentée par l'opérateur et l'opérande *)
  | Unaire of unaire * expression
  (* Opération binaire représentée par l'opérateur, l'opérande gauche et l'opérande droite *)
  | Binaire of binaire * expression * expression

(** Instructions de Rat *)
type bloc = instruction list
and instruction =
  (* Déclaration de variable représentée par son type, son nom et l'expression d'initialisation *)
  | Declaration of typ * string * expression
  (* Affectation d'une variable représentée par son nom et la nouvelle valeur affectée *)
  | Affectation of string * expression
  (* Déclaration d'une constante représentée par son nom et sa valeur (entier) *)
  | Constante of string * int
  (* Affichage d'une expression *)
  | Affichage of expression
  (* Conditionnelle représentée par la condition, le bloc then et le bloc else *)
  | Conditionnelle of expression * bloc * bloc
  (*Boucle TantQue représentée par la conditin d'arrêt de la boucle et le bloc d'instructions *)
  | TantQue of expression * bloc
  (* return d'une fonction *)
  | Retour of expression

(** Structure des fonctions de Rat *)
type fonction = Fonction of typ * string * (typ * string) list * bloc
(* type de retour - nom - liste des paramètres (association type et nom) - corps de la fonction *)

(** Structure d'un programme Rat *)
type programme = Programme of fonction list * bloc
(* liste de fonction - programme principal *)

end


(* ********************************************* *)
(* AST après la phase d'analyse des identifiants *)
(* ********************************************* *)
module AstTds =
struct

  (** Expressions après la gestion des identifiants *)
  (* ~ expression de l'AST syntaxique où les noms des identifiants ont été
  remplacés par les informations associées aux identificateurs *)
  type expression =
    | AppelFonction of Tds.info * expression list
    | Ident of Tds.info (* le nom de l'identifiant est remplacé par ses informations *)
    | Booleen of bool
    | Entier of int
    | Unaire of AstSyntax.unaire * expression
    | Binaire of AstSyntax.binaire * expression * expression

  (** Instructions après la gestion des identifiants *)
  (* ~ instruction de l'AST syntaxique où les noms des identifiants ont été
  remplacés par les informations associées aux identificateurs
  + suppression de nœuds (const) *)
  type bloc = instruction list
  and instruction =
    | Declaration of typ * Tds.info * expression (* le nom de l'identifiant est remplacé par ses informations *)
    | Affectation of  Tds.info * expression (* le nom de l'identifiant est remplacé par ses informations *)
    | Affichage of expression
    | Conditionnelle of expression * bloc * bloc
    | TantQue of expression * bloc
    | Retour of expression * Tds.info  (* les informations sur la fonction à laquelle est associé le retour *)


  (** Structure des fonctions après la gestion des identifiants *)
  (* type de retour - informations associées à l'identificateur (dont son nom) - liste des paramètres (association type et information sur les paramètres) - corps de la fonction *)
  type fonction = Fonction of typ * Tds.info * (typ * Tds.info) list * bloc

  (** Structure d'un programme après la gestion des identifiants *)
  type programme = Programme of fonction list * bloc

end


(* ******************************* *)
(* AST après la phase de typage *)
(* ******************************* *)
module AstType =
struct

  (** Opérateurs unaires après la résolution des types *)
  type unaire = AstSyntax.unaire

  (** Opérateurs binaires après la résolution des types *)
  (* ~ résolution de la surcharge *)
  type binaire = Fraction | PlusInt | PlusRat | MultInt | MultRat | EquInt | EquBool | Inf

  (** Expressions après la résolution des types *)
  (* = expression de AstTds avec opérateur sans surcharge *)
  type expression =
    | AppelFonction of Tds.info * expression list
    | Ident of Tds.info
    | Booleen of bool
    | Entier of int
    | Unaire of unaire * expression
    | Binaire of binaire * expression * expression

  (** Instructions après la résolution des types *)
  (* = instruction de AstTds + informations associées aux identificateurs, mises à jour *)
  (* + résolution de la surcharge de l'affichage *)
  type bloc = instruction list
   and instruction =
    | Declaration of Tds.info * expression
    | Affectation of Tds.info * expression
    | AffichageInt of expression
    | AffichageRat of expression
    | AffichageBool of expression
    | Conditionnelle of expression * bloc * bloc
    | TantQue of expression * bloc
    | Retour of expression * Tds.info


  (** Structure des fonctions après la résolution des types *)
  (* informations associées à l'identificateur (dont son nom), liste des paramètres, corps *)
  type fonction = Fonction of Tds.info * Tds.info list * bloc

  (** Structure d'un programme après la résolution des types *)
  type programme = Programme of fonction list * bloc

end

(* ******************************* *)
(* AST après la phase de placement *)
(* ******************************* *)
module AstPlacement =
struct

  (** Expressions après le placement mémoire *)
  (* = expression de AstType  *)
  type expression = AstType.expression

  (** Instructions après le placement mémoire *)
  type bloc = instruction list * int (* taille du bloc *)
   and instruction =
   | Declaration of Tds.info * expression
   | Affectation of Tds.info * expression
   | AffichageInt of expression
   | AffichageRat of expression
   | AffichageBool of expression
   | Conditionnelle of expression * bloc * bloc
   | TantQue of expression * bloc
   | Retour of expression * int * int (* taille du retour et taille des paramètres *)

  (** Structure des fonctions après le placement mémoire *)
  (* informations associées à l'identificateur (dont son nom), liste de paramètres, corps, expression de retour *)
  (* Plus besoin de la liste des paramètres mais on la garde pour les tests du placements mémoire *)
  type fonction = Fonction of Tds.info * Tds.info list * bloc

  (** Structure d'un programme après le placement mémoire *)
  type programme = Programme of fonction list * bloc

end
