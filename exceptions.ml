open Type
open Ast.AstSyntax

(** Exceptions pour la gestion des identificateurs *)
exception DoubleDeclaration of string 
exception IdentifiantNonDeclare of string 
exception MauvaiseUtilisationIdentifiant of string 

(** Exceptions pour le typage *)
exception TypeInattendu of typ * typ                       (** [TypeInattendu (type_reel, type_attendu)] *)
exception TypesParametresInattendus of typ list * typ list (** [TypesParametresInattendus (types_reels, types_attendus) *)
exception TypeBinaireInattendu of binaire * typ * typ      (** [TypeBinaireInattendu (op, type_gauche, type_droit) *)

(** Utilisation illégale de return dans le programme principal *)
exception RetourDansMain
