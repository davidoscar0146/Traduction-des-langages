(* Module de la passe de gestion des identifiants *)
(* doit être conforme à l'interface Passe *)
open Tds
open Exceptions
open Ast

type t1 = Ast.AstSyntax.programme
type t2 = Ast.AstTds.programme


(** Passe de gestion des identifiants pour une expresion :
    [analyse_tds_expression expr] est la traduction de l'expression [expr]
    dans l'AST de gestion des identifiants
    @param [tds : tds] : table des symboles courante
    @param [expr : AstSyntax.expression] : AST d'expression à traduire
    @raise TODO
    *)
let rec analyse_tds_expression (tds : tds) (expr : AstSyntax.expression) : AstTds.expression =
    match expr with
    | AstSyntax.Booleen b               -> AstTds.Booleen b
    | AstSyntax.Entier n                -> AstTds.Entier n
    | AstSyntax.Ident nom               -> 
        begin
            match chercherGlobalement tds nom with
            | None -> raise (IdentifiantNonDeclare nom)
            | Some (InfoVar _ as info)      -> AstTds.Ident info
            | Some (InfoConst {valeur; _})  -> AstTds.Entier valeur
            | Some (InfoFun _)              -> raise (MauvaiseUtilisationIdentifiant nom)
        end
    | AstSyntax.Unaire (op, e)          -> 
        let ne = analyse_tds_expression tds e in
        AstTds.Unaire (op, ne)
    | AstSyntax.Binaire (op, e1, e2)    ->
        let ne1 = analyse_tds_expression tds e1 in
        let ne2 = analyse_tds_expression tds e2 in
        AstTds.Binaire (op, ne1, ne2)
    | AstSyntax.AppelFonction (nom, lp)  ->
        begin
            match chercherGlobalement tds nom with
            | None                      -> raise (IdentifiantNonDeclare nom)
            | Some (InfoFun _ as info)  ->
                let nlp = List.map (analyse_tds_expression tds) lp in
                AstTds.AppelFonction (info, nlp)
            | Some _                    -> raise (MauvaiseUtilisationIdentifiant nom)
        end


(** Passe de gestion des identifiants pour une instruction :
    [analyse_tds_instruction tds info_opt instr] est la traduction de
    l'instruction [instruction] dans l'AST de gestion des identifiants
    @param [tds : tds] : table des symboles courante
    @param [info_opt : info option] : une info optionnel correspondant à l'information de la fonction si l'instrution se trouve dans le corps d'une fonction
    @param [instr : AstSyntax.instruction] : AST d'instruction à traduire
    @raise [DoubleDeclaration] si l'instruction est une déclaration dont le nom de l'identifiant est déjà présent localement dans [tds]
    @raise [IdentifiantNonDeclare] si l'instruction est une affection sur un identifiant non présent dans [tds]
    @raise [MauvaiseUtilisationIdentifiant] si l'instruction est une affection sur un identifiant qui ne correspond pas à une variable
    @raise [RetourDansMain] si l'instruction est un retour en dehors du corps d'une fonction
    *)
let rec analyse_tds_instruction (tds : tds) (info_opt : info option) (instr : AstSyntax.instruction) : AstTds.instruction option =
  match instr with
  | Declaration (typ, nom, expr) ->
      begin
        match chercherLocalement tds nom with
        | None ->
            (* L'identifiant n'est pas trouvé dans la tds locale,
            il n'a donc pas été déclaré dans le bloc courant *)
            (* Vérification de la bonne utilisation des identifiants dans l'expression *)
            (* et obtention de l'expression transformée *)
            let expr' = analyse_tds_expression tds expr in
            (* Création de l'information associée à l'identfiant *)
            let info = InfoVar { nom; typ = Undefined; dep = 0; base = "" } in
            (* Ajout de l'information (pointeur) dans la tds *)
            ajouter tds nom info;
            (* Renvoie de la nouvelle déclaration où le nom a été remplacé par l'information
            et l'expression remplacée par l'expression issue de l'analyse *)
            Some (Declaration (typ, info, expr'))
        | Some _ ->
            (* L'identifiant est trouvé dans la tds locale,
            il a donc déjà été déclaré dans le bloc courant *)
            raise (DoubleDeclaration nom)
      end
  | Affectation (nom, expr) ->
      begin
        match chercherGlobalement tds nom with
        | None ->
            (* L'identifiant n'est pas trouvé dans la tds globale. *)
            raise (IdentifiantNonDeclare nom)
        | Some (InfoVar _ as info) ->
            (* L'identifiant est trouvé dans la tds globale,
            il a donc déjà été déclaré. L'information associée est récupérée. *)
            (* Vérification de la bonne utilisation des identifiants dans l'expression *)
            (* et obtention de l'expression transformée *)
            let ne = analyse_tds_expression tds expr in
            (* Renvoie de la nouvelle affectation où le nom a été remplacé par l'information
               et l'expression remplacée par l'expression issue de l'analyse *)
            Some (Affectation (info, ne))
        |  _ ->
            (* Modification d'une constante ou d'une fonction *)
            raise (MauvaiseUtilisationIdentifiant nom)
      end
  | Constante (nom, valeur) ->
      begin
        match chercherLocalement tds nom with
        | None ->
          (* L'identifiant n'est pas trouvé dans la tds locale,
             il n'a donc pas été déclaré dans le bloc courant *)
          (* Ajout dans la tds de la constante *)
          ajouter tds nom (InfoConst { nom; valeur });
          (* Suppression du noeud de déclaration des constantes devenu inutile *)
          None
        | Some _ ->
          (* L'identifiant est trouvé dans la tds locale,
          il a donc déjà été déclaré dans le bloc courant *)
          raise (DoubleDeclaration nom)
      end
  | Affichage expr ->
      (* Vérification de la bonne utilisation des identifiants dans l'expression *)
      (* et obtention de l'expression transformée *)
      let expr' = analyse_tds_expression tds expr in
      (* Renvoie du nouvel affichage où l'expression remplacée par l'expression issue de l'analyse *)
      Some (Affichage expr')
  | Conditionnelle (cond, bloc_then, bloc_else) ->
      (* Analyse de la condition *)
      let cond' = analyse_tds_expression tds cond in
      (* Analyse du bloc then *)
      let bloc_then' = analyse_tds_bloc tds info_opt bloc_then in
      (* Analyse du bloc else *)
      let bloc_else' = analyse_tds_bloc tds info_opt bloc_else in
      (* Renvoie la nouvelle structure de la conditionnelle *)
      Some (Conditionnelle (cond', bloc_then', bloc_else'))
  | TantQue (cond, bloc) ->
      (* Analyse de la condition *)
      let cond' = analyse_tds_expression tds cond in
      (* Analyse du bloc *)
      let bloc' = analyse_tds_bloc tds info_opt bloc in
      (* Renvoie la nouvelle structure de la boucle *)
      Some (TantQue (cond', bloc'))
  | Retour expr ->
      begin
      (* On récupère l'information associée à la fonction à laquelle le return est associée *)
      match info_opt with
        (* Il n'y a pas d'information -> l'instruction est dans le bloc principal : erreur *)
      | None -> raise RetourDansMain
        (* Il y a une information -> l'instruction est dans une fonction *)
      | Some info ->
        (* Analyse de l'expression *)
        Some (Retour (analyse_tds_expression tds expr, info))
      end


(** Passe de gestion des identifiants pour un bloc d'instruction :
    [analyse_tds_bloc tds info_opt li] est la traduction du bloc
    d'instructions [li] dans l'AST de gestion des identifiants
    @param [tds : tds] : table des symboles courante
    @param [info_opt : info option] : une info optionnel correspondant à l'information de la fonction si l'instrution se trouve dans le corps d'une fonction
    @param [li : AstSyntax.bloc] : AST de bloc à traduire *)
and analyse_tds_bloc (tds : tds) (info_opt : info option) (li : AstSyntax.bloc) : AstTds.bloc =
  (* Entrée dans un nouveau bloc, donc création d'une nouvelle tds locale
  pointant sur la table du bloc parent *)
  let tdsbloc = creerTDSFille tds in
  (* Analyse des instructions du bloc avec la tds du nouveau bloc.
     Cette tds est modifiée par effet de bord *)
   let nli = List.filter_map (analyse_tds_instruction tdsbloc info_opt) li in
   (* afficher_locale tdsbloc ; *) (* décommenter pour afficher la table locale *)
   nli


(** Passe de gestion des identifiants pour une fonction :
    [analyse_tds_fonction maintds f] est la traduction de la fonction [f]
    dans l'AST de gestion des identifiants
    @param [maintds : tds] : table des symboles principale du programme
    @param [f : AstSyntax.fonction] : AST de fonction à traduire *)
let analyse_tds_fonction (maintds : tds) (AstSyntax.Fonction(t,f,lp,li)) : AstTds.fonction =
    match chercherLocalement maintds f with
    | Some _ -> raise (DoubleDeclaration f)
    | None ->
        let info = InfoFun {
            nom = f;
            typ = Undefined;
            params = []
        } in
        ajouter maintds f info;
        let tdsf = creerTDSFille maintds in
        let nlp = List.map 
                    (fun (tp, nom) ->
                        match chercherLocalement tdsf nom with
                        | Some _    -> raise (DoubleDeclaration nom)
                        | None      -> 
                            let infop = InfoVar {
                                nom = nom;
                                typ = Undefined;
                                dep = 0;
                                base = ""
                            } in
                            ajouter tdsf nom infop;
                            (tp, infop)
                    ) lp in
                    let nli = analyse_tds_bloc tdsf (Some info) li in
                    AstTds.Fonction (t, info, nlp, nli)


(** Passe de gestion des identifiants pour un programme :
    [analyser p] est la traduction de l'AST de programme [p] dans l'AST de
    gestion des identifiants
    @param [p : AstTds.programme] : AST de programme à traduire *)
let analyser (AstSyntax.Programme (fonctions,prog)) : AstTds.programme =
  let tds = creerTDSMere () in
  let nf = List.map (analyse_tds_fonction tds) fonctions in
  let nb = analyse_tds_bloc tds None prog in
  Programme (nf,nb)
