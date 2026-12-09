open Ast
open Tds
open Type
open Tam

type t1 = AstPlacement.programme
type t2 = string

let rec analyse_code_expression expression = 
    match expression with
    | AstType.Entier n -> loadl_int n
    | AstType.Booleen b -> loadl_int (if b then 1 else 0)
    | AstType.Ident info -> begin
        match info with
        | InfoConst c -> loadl_int c.valeur
        | InfoVar v -> load (getTaille v.typ) v.dep v.base
        | _ -> failwith "Identifiant invalide"
    end
    | AstType.Unaire (op, e) ->
        let code = analyse_code_expression e in
        begin
            match op with
            | AstSyntax.Numerateur -> code ^ pop 0 1
            | AstSyntax.Denominateur -> code ^ pop 1 1
        end
    | AstType.Binaire(op, e1, e2) ->
        let code1 = analyse_code_expression e1 in
        let code2 = analyse_code_expression e2 in
        let operation = 
            match op with
            | AstType.Fraction -> call "ST" "norm"
            | AstType.PlusInt -> subr "IAdd"
            | AstType.PlusRat -> call "ST" "RAdd"
            | AstType.MultInt -> subr "IMul"
            | AstType.MultRat -> call "ST" "RMul"
            | AstType.EquInt -> subr "IEq"
            | AstType.EquBool -> subr "IEq"
            | AstType.Inf -> subr "ILss"
        in
        code1 ^ code2 ^ operation
    |AstType.AppelFonction (info, expressions) -> begin
        match info with
        | InfoFun f ->
            let code_parametres = String.concat "" (List.map analyse_code_expression expressions) in
            code_parametres ^ call "SB" f.nom
        | _ -> failwith "Appel de fonction invalide"
    end

let rec analyse_code_instruction instruction = 
    match instruction with
    | AstPlacement.Declaration (info, expression) -> begin
        match info with
        | InfoVar v ->
            let taille = getTaille v.typ in
            push taille
            ^ analyse_code_expression expression
            ^ store taille v.dep v.base
        | _ -> failwith "Declaration invalide"
    end
    | AstPlacement.Affectation (info, expression) -> begin
        match info with
        | InfoVar v ->
            analyse_code_expression expression 
            ^ store (getTaille v.typ) v.dep v.base
        | _ -> failwith "Affectation invalide"
    end
    | AstPlacement.AffichageInt expression ->
        analyse_code_expression expression
        ^ subr "IOut"
    | AstPlacement.AffichageBool expression ->
        analyse_code_expression expression
        ^ subr "BOut"
    | AstPlacement.AffichageRat expression ->
        analyse_code_expression expression
        ^ call "ST" "ROut"
    | AstPlacement.Conditionnelle (condition, bloc_then, bloc_else) ->
        let etiquette_else = Code.getEtiquette () in
        let etiquette_fin = Code.getEtiquette () in
        analyse_code_expression condition
        ^ jumpif 0 etiquette_else
        ^ analyse_code_bloc bloc_then
        ^ jump etiquette_fin
        ^ label etiquette_else
        ^ analyse_code_bloc bloc_else
        ^ label etiquette_fin
    | AstPlacement.TantQue (condition, bloc) ->
        let etiquette_debut = Code.getEtiquette () in
        let etiquette_fin = Code.getEtiquette () in 
        label etiquette_debut
        ^ analyse_code_expression condition
        ^ jumpif 0 etiquette_fin
        ^ analyse_code_bloc bloc
        ^ jump etiquette_debut
        ^ label etiquette_fin
    | AstPlacement.Retour (expression, taille_retour, taille_parametres) ->
        analyse_code_expression expression
        ^ return taille_retour taille_parametres

and analyse_code_bloc (instructions, taille) = 
    let code = List.map analyse_code_instruction instructions in
    String.concat "" code ^ pop 0 taille

let analyse_code_fonction (AstPlacement.Fonction (info, _, bloc)) = 
    match info with
    | InfoFun f ->
        label f.nom
        ^ analyse_code_bloc bloc
        ^ halt
    | _ -> failwith "Fonction invalide"

let analyser (AstPlacement.Programme (fonctions, bloc)) = 
    let code_fonctions = String.concat "" (List.map analyse_code_fonction fonctions) in
    Code.getEntete ()
    ^ code_fonctions
    ^ label "main"
    ^ analyse_code_bloc bloc
    ^ halt