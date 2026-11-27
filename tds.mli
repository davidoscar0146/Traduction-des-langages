open Type

(** Définition du type des informations associées aux identifiants *)
type info =
  (* Information associée à une constante : son nom (non indispensable mais aide au test et debbugage) et sa valeur *)
  | InfoConst of { nom : string; valeur : int }
  (* Information associée à une variable : son nom (non indispensable mais aide au test et debbugage),
  son type, et son adresse ie son déplacement (int) par rapport à un registre (string) *)
  | InfoVar of { nom : string; mutable typ : typ; mutable dep : int; mutable base : string }
  (* Information associée à une fonction : son nom (utile pour l'appel), son type de retour et la liste des types des paramètres *)
  | InfoFun of { nom : string; mutable typ : typ; mutable params : typ list }

(** Table des symboles *)
type tds

(* Données stockées dans la tds et dans les AST : information dans record mutable *)

(** Création d'une table des symboles à la racine
    [creerTDSMere ()] initialise une table des symboles vierge *)
val creerTDSMere : unit -> tds

(** Création d'une table des symboles fille
    [creerTDSFille tds] est une table des symboles fille héritant de
    la table mère [tds]
    @param [tds : tds] : table des symboles mère de la table créée *)
val creerTDSFille : tds -> tds

(** Ajoute d'information dans la table des symboles locale
    [ajouter tds nom info] ajoute l'association entre l'identifiant [nom]
    et les informations [info] dans la tablea des symboles [tds].
    Si l'identifiant est déjà présent dans TDS, l'information est écrasée.
    @param [tds : tds] : table des symboles courantes
    @param [nom : string] : nom de l'identifiant
    @param [info : info] : information à associer à l'identifiant *)
val ajouter : tds -> string -> info -> unit

(** Recherche locale d'un identifiant
   [chercherLocalement tds nom] est :
   - [None] si l'identifiant [nom] n'est pas présent localement dans [tds]
   - [Some info] avec [info] l'information associée à l'identifiant [nom], sinon
   @param [tds : tds] : table des symboles courantes
   @param [nom : string] : nom de l'identifiant recherché *)
val chercherLocalement : tds -> string -> info option

(** Recherche globale d'un identifiant
   [chercherGlobalement tds nom] est :
   - [None] si l'identifiant [nom] n'est pas présent dans [tds] et aucune de
     ses tables parentes
   - [Some info] avec [info] l'information associée à l'identifiant [nom], sinon
   @param [tds : tds] : table des symboles courantes
   @param [nom : string] : nom de l'identifiant recherché *)
val chercherGlobalement : tds -> string -> info option

(** Affichage table courante
    [afficher_locale tds] afficher la table des symboles courante [tds] *)
val afficher_locale : tds -> unit

(** Affichage table globale
    [afficher_locale tds] afficher récuresivement la table des symboles [tds]
    et toutes ses tables parentes
    @param [tds : tds] : table des symboles courante *)
val afficher_globale : tds -> unit

(** Modification du type d'une variable
    [modifier_type_variable typ info] modifie l'information mutable de type
    dans le record [r] si et seulement si [info] est [InfoVar r].
    Sinon ne fait rien
    @param [typ : typ] : nouveau type de la variable associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
val modifier_type_variable : typ -> info -> unit

(** Modification de la signature de type d'une fonction
    [modifier_type_fonction ret params info] modifie l'information mutable
    de type dans le record [r] si et seulement si [info] est [InfoFun r],
    avec [ret] comme nouvea type de retour et [params] comme type des
    paramètres. Sinon ne fait rien
    @param [ret : typ] : nouveau type de retour de la fonction associée à [info]
    @param [params : typ list] : nouveaux types des paramètres de la fonction associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
val modifier_type_fonction : typ -> typ list -> info -> unit

(** Modification du placement mémoire d'une variable
    [modifier_adresse_variable dep base info] modifie l'information mutable
    de placement mémoire dans le record [r] si et seulement si [info] est
    [InfoVar r], avec [dep] le déplacement dans la base par rapport à la
    base [base]. Sinon ne fait rien
    @param [dep : int] : nouveau déplacement dans la pile de la variable associée à [info]
    @param [base : string] : nouvelle base dans la pile de la variable associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
val modifier_adresse_variable : int -> string -> info -> unit
