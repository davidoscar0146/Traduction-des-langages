open Hashtbl
open Type

(** Définition du type des informations associées aux identifiants *)
type info =
  | InfoConst of { nom : string; valeur : int }
  | InfoVar of { nom : string; mutable typ : typ; mutable dep : int; mutable base : string }
  | InfoFun of { nom : string; mutable typ : typ; mutable params : typ list }

(* Table des symboles hiérarchique
 * Les tables locales sont codées à l'aide d'une hashtable *)
type tds =
  | Nulle
  (* Table courante : la table mère - la table courante *)
  | Courante of tds * (string, info) Hashtbl.t


(** Création d'une table des symboles à la racine
    [creerTDSMere ()] initialise une table des symboles vierge *)
let creerTDSMere () = Courante (Nulle, Hashtbl.create 100)

(** Création d'une table des symboles fille
    [creerTDSFille tds] est une table des symboles fille héritant de
    la table mère [tds]
    @param [tds : tds] : table des symboles mère de la table créée *)
let creerTDSFille mere = Courante (mere, Hashtbl.create 100)


(** Ajoute d'information dans la table des symboles locale
    [ajouter tds nom info] ajoute l'association entre l'identifiant [nom]
    et les informations [info] dans la tablea des symboles [tds].
    Si l'identifiant est déjà présent dans TDS, l'information est écrasée.
    @param [tds : tds] : table des symboles courantes
    @param [nom : string] : nom de l'identifiant
    @param [info : info] : information à associer à l'identifiant *)
let ajouter tds nom info =
  match tds with
  | Nulle -> failwith "Ajout dans une table vide"
  | Courante (_,c) -> Hashtbl.add c nom info

(** Recherche locale d'un identifiant
   [chercherLocalement tds nom] est :
   - [None] si l'identifiant [nom] n'est pas présent localement dans [tds]
   - [Some info] avec [info] l'information associée à l'identifiant [nom], sinon
   @param [tds : tds] : table des symboles courantes
   @param [nom : string] : nom de l'identifiant recherché *)
let chercherLocalement tds nom =
  (* Ne cherche que dans la tds de plus bas niveau *)
  match tds with
  | Nulle -> None
  | Courante (_,c) ->  find_opt c nom 

(* TESTS *)
let%test _ = chercherLocalement (creerTDSMere()) "x" = None
let%test _ = 
  let tds = creerTDSMere() in
  let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
  let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
  ajouter tds "x" ix;
  ajouter tds "y" iy;
  chercherLocalement tds "x" = Some ix
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    chercherLocalement tds "y" = Some iy
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    chercherLocalement tds "z" = None
let%test _ = 
  let tds = creerTDSMere() in
  let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
  let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
  ajouter tds "x" ix;
  ajouter tds "y" iy;
  let tdsf = creerTDSFille(tds) in
  let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
  let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
  ajouter tdsf "x" ix2;
  ajouter tdsf "z" iz;
  chercherLocalement tds "x" = Some ix
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tds "y" = Some iy
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tds "z" = None
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tdsf "y" = None
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tdsf "x" = Some ix2
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tdsf "z" = Some iz
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherLocalement tdsf "a" = None

(** Recherche globale d'un identifiant
   [chercherGlobalement tds nom] est :
   - [None] si l'identifiant [nom] n'est pas présent dans [tds] et aucune de
     ses tables parentes
   - [Some info] avec [info] l'information associée à l'identifiant [nom], sinon
   @param [tds : tds] : table des symboles courantes
   @param [nom : string] : nom de l'identifiant recherché *)
let rec chercherGlobalement tds nom =
  (* Si l'identificateur n'est pas présent dans la tds de plus bas niveau
   * la recherche est effectuée dans sa table mère et ainsi de suite
   * jusqu'à trouver (ou pas) l'identificateur *)
  match tds with
  | Nulle -> None
  | Courante (m,c) ->
    match find_opt c nom with
      | Some _ as i -> i
      | None -> chercherGlobalement m nom 

(* TESTS *)

let%test _ = chercherGlobalement (creerTDSMere()) "x" = None
let%test _ = 
  let tds = creerTDSMere() in
  let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
  let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
  ajouter tds "x" ix;
  ajouter tds "y" iy;
  chercherGlobalement tds "x" = Some ix
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    chercherGlobalement tds "y" = Some iy
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    chercherGlobalement tds "z" = None
let%test _ = 
  let tds = creerTDSMere() in
  let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
  let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
  ajouter tds "x" ix;
  ajouter tds "y" iy;
  let tdsf = creerTDSFille(tds) in
  let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
  let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
  ajouter tdsf "x" ix2;
  ajouter tdsf "z" iz;
  chercherGlobalement tds "x" = Some ix
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tds "y" = Some iy
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tds "z" = None
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tdsf "y" = Some iy
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tdsf "x" = Some ix2
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tdsf "z" = Some iz
let%test _ = 
    let tds = creerTDSMere() in
    let ix = InfoVar { nom = "x"; typ = Rat; dep = 0; base  = "SB" } in
    let iy = InfoVar { nom = "y"; typ = Int; dep = 2; base  = "SB" } in
    ajouter tds "x" ix;
    ajouter tds "y" iy;
    let tdsf = creerTDSFille(tds) in
    let ix2 = InfoVar { nom = "x"; typ = Bool; dep = 3; base  = "LB" } in
    let iz = InfoVar { nom = "z"; typ = Rat; dep = 4; base  = "LB" } in
    ajouter tdsf "x" ix2;
    ajouter tdsf "z" iz;
    chercherGlobalement tdsf "a" = None


(* Convertie une info en une chaine de caractère - pour affichage *)
let string_of_info info =
  match info with
  | InfoConst { nom; valeur } -> "Constante "^nom^" : "^(string_of_int valeur)
  | InfoVar { nom; typ; dep; base } -> "Variable "^nom^" : "^(string_of_type typ)^" "^(string_of_int dep)^"["^base^"]"
  | InfoFun { nom; typ; params } -> "Fonction "^nom^" : "^(List.fold_right (fun elt tq -> if tq = "" then (string_of_type elt) else (string_of_type elt)^" * "^tq) params "" )^
                      " -> "^(string_of_type typ)

(** Affichage table courante
    [afficher_locale tds] afficher la table des symboles courante [tds] *)
let afficher_locale tds =
  match tds with
  | Nulle -> print_newline ()
  |Courante (_,c) -> Hashtbl.iter ( fun n info -> (print_string (n^" : "^(string_of_info  info)^"\n"))) c

(** Affichage table globale
    [afficher_locale tds] afficher récuresivement la table des symboles [tds]
    et toutes ses tables parentes
    @param [tds : tds] : table des symboles courante *)
let afficher_globale tds =
  (* Affiche la tds locale et récursivement *)
  let rec afficher tds indent =
    match tds with
    | Nulle -> print_newline ()
    | Courante (m,c) -> if Hashtbl.length c = 0
                        then print_string (indent^"<empty>\n")
                        else Hashtbl.iter ( fun n info -> (print_string (indent^n^" : "^(string_of_info info)^"\n"))) c ; afficher m (indent^"  ")
  in afficher tds ""


(** Modification du type d'une variable
    [modifier_type_variable typ info] modifie l'information mutable de type
    dans le record [r] si et seulement si [info] est [InfoVar r].
    Sinon ne fait rien
    @param [typ : typ] : nouveau type de la variable associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
let modifier_type_variable (t : typ) (i : info) : unit =
  (* Modifie le type si c'est une InfoVar, ne fait rien sinon *)
  match i with
  | InfoVar r -> r.typ <- t
  | _ -> failwith "Appel modifier_type_variable pas sur un InfoVar"

let%test _ = 
  let info = InfoVar { nom = "x"; typ = Undefined; dep = 4; base = "SB" } in
  modifier_type_variable Rat info;
  match info with
  | InfoVar { nom = "x"; typ = Rat; dep = 4; base = "SB" } -> true
  | _ -> false
 
(** Modification de la signature de type d'une fonction
    [modifier_type_fonction ret params info] modifie l'information mutable
    de type dans le record [r] si et seulement si [info] est [InfoFun r],
    avec [ret] comme nouvea type de retour et [params] comme type des
    paramètres. Sinon ne fait rien
    @param [ret : typ] : nouveau type de retour de la fonction associée à [info]
    @param [params : typ list] : nouveaux types des paramètres de la fonction associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
let modifier_type_fonction (ret : typ) (params : typ list) (i : info) : unit =
  (* Modifie les types de retour et des paramètres si c'est une InfoFun,
   * ne fait rien sinon *)
  match i with
  | InfoFun r -> r.typ <- ret; r.params <- params
  | _ -> failwith "Appel modifier_type_fonction pas sur un InfoFun"

let%test _ = 
  let info = InfoFun { nom = "f"; typ = Undefined; params  = [] } in
  modifier_type_fonction Rat [Int ; Int] info;
  match info with
  | InfoFun { nom = "f"; typ = Rat; params = [Int ; Int] } -> true
  | _ -> false
 
(** Modification du placement mémoire d'une variable
    [modifier_adresse_variable dep base info] modifie l'information mutable
    de placement mémoire dans le record [r] si et seulement si [info] est
    [InfoVar r], avec [dep] le déplacement dans la base par rapport à la
    base [base]. Sinon ne fait rien
    @param [dep : int] : nouveau déplacement dans la pile de la variable associée à [info]
    @param [base : string] : nouvelle base dans la pile de la variable associée à [info]
    @param [info : info] : information de l'identifiant à mettre à jour *)
let modifier_adresse_variable (dep : int) (base : string) (i : info) : unit =
  (* Modifie l'emplacement (dépl, registre) si c'est une InfoVar,
   * ne fait rien sinon *)
  match i with
  | InfoVar r -> r.dep <- dep; r.base <- base
  | _ -> failwith "Appel modifier_adresse_variable pas sur un InfoVar"

let%test _ = 
  let info = InfoVar { nom = "x"; typ = Rat; dep = 0; base = "" } in
  modifier_adresse_variable 10 "LB" info;
  match info with
  | InfoVar { nom = "x"; typ = Rat; dep = 10; base = "LB" } -> true
  | _ -> false
