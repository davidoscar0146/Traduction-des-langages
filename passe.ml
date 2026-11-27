(** Interface définissant une passe *)
module type Passe =
sig
  (** type des AST en entrée de la passe *)
  type t1
  (** type des AST en sortie de la passe *)
  type t2

  (** Fonction d'analyse de la passe
      [analyser ast] transforme un AST du langage d'entrée de la passe en
      AST du langage de sortie
      @param [ast : t1] : AST en entrée de la passe *)
  val analyser : t1 -> t2
end

(** Dummy Passe de Gestion des identifiants : AstSyntax.programme -> AstTds.programme
      => Ne fait rien
    Nécessaire aux compilateurs intermédiaires (non complets) *)
module PasseTdsNop : Passe  with type t1 = Ast.AstSyntax.programme and type t2 =  Ast.AstTds.programme =
struct
  type t1 = Ast.AstSyntax.programme
  type t2 = Ast.AstTds.programme

  let analyser _ =  Ast.AstTds.Programme([],[])

end

(** Dummy Passe de typage : AstTds.programme -> AstType.programme
      => Ne fait rien
    Nécessaire aux compilateurs intermédiaires (non complets) *)
module PasseTypeNop : Passe  with type t1 = Ast.AstTds.programme and type t2 = Ast.AstType.programme =
struct
  type t1 = Ast.AstTds.programme
  type t2 =  Ast.AstType.programme

  let analyser _ =  Ast.AstType.Programme([],[])

end

(** Dummy Passe de Placement mémoire : AstType.programme -> AstPlacement.programme
      => Ne fait rien
    Nécessaire aux compilateurs intermédiaires (non complets) *)
module PassePlacementNop : Passe  with type t1 =  Ast.AstType.programme and type t2 = Ast.AstPlacement.programme =
struct
  type t1 = Ast.AstType.programme
  type t2 = Ast.AstPlacement.programme

  let analyser _ = Ast.AstPlacement.Programme([],([],0))

end

(** Dummy Passe de Génération de code TAM : AstPlacement.programme -> string
      => Ne fait rien
    Nécessaire aux compilateurs intermédiaires (non complets) *)
module PasseCodeNop : Passe  with type t1 = Ast.AstPlacement.programme and type t2 = string =
struct
  type t1 = Ast.AstPlacement.programme
  type t2 = string

  let analyser _ = ""

end

(** Passe d'affichage des placements mémoire : AstPlacement.programme -> (string * (string * (int * string)) list) list
      => Affiche les adresses des variables
  Pour tester les paramètres des fonctions, il est nécessaire de les mettre en retour *)
module VerifPlacement =
struct
  open Ast
  open Tds


  (** Adresses mémoire des variables d'une instruction :
      [analyser_instruction i] renvoie la liste des variables déclarées dans
      l'instruction [i] et leurs adresses mémoire.
      @param [i : AstPlacement.instruction] : AST d'instruction à analyser *)
  let rec analyser_instruction (i : AstPlacement.instruction) : (string * (int * string)) list =
    match i with
    | Declaration (InfoVar { nom; dep; base; _ },_) ->
        [(nom,(dep,base))]
    | Declaration (_,_) -> []
    | Conditionnelle(_,(bt,_),(be,_)) -> (List.flatten (List.map (analyser_instruction) bt))@(List.flatten (List.map (analyser_instruction) be))
    | TantQue (_,(b,_)) -> (List.flatten (List.map (analyser_instruction) b))
    | _ -> []

  (** Adresse mémoire d'un paramètre de fonction :
      [analyser_param info] renvoie la liste singleton contenant le nom
      de la variable correspondant au paramètre [info] et son adresse
      mémoire.
      @param [info : Tds.info] : Info de la table des symboles *)
  let analyser_param (info : info) : (string * (int * string)) list =
    match info with
      | InfoVar { nom; dep; base; _ } -> [(nom,(dep,base))]
    | _ -> []

  (** Affichage des placement d'une :
      [analyser_fonction f] est la liste des variables et des paramètres
      contenus dans l'AST de fonction [f] avec leurs adresses mémoire,
      caractérisé par le nom de la fonction.
      @param [f : AstPlacement.fonction] : AST de fonction à analyser *)
  let analyser_fonction (AstPlacement.Fonction(info,lp,(li,_))) : (string * (string * (int * string)) list) list=
    (*La liste des paramètres n'est plus présente, pour tester le placement des paramètres, on utilisera une astuce :
    il faudra écrire un programme qui renvoie le paramètre *)
    match info with
    | InfoFun { nom; _ } ->
        [(nom,(List.flatten (List.map analyser_param lp))@(List.flatten (List.map (analyser_instruction) li)))]
    | _ -> failwith "Internal error"


  (** Affichage des placement du programme :
      [analyser p] est la liste des variables et des paramètres
      contenus dans l'AST de programme [p] avec leurs adresses mémoire.
      @param [p : AstType.programme] : AST de programme à analyser *)
  let analyser (AstPlacement.Programme (fonctions, (prog,_))) : (string * (string * (int * string)) list) list =
    ("main", List.flatten (List.map (analyser_instruction) prog))::(List.flatten (List.map (analyser_fonction) fonctions))

end
