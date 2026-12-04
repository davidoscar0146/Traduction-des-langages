open Ast
open Tds
open Type

type t1 = AstType.programme
type t2 = AstPlacement.programme 

let placer_declaration dep base info expression = 
  match info with
  | InfoVar v -> 
    let taille = getTaille v.typ in
    modifier_adresse_variable dep base info;
    (AstPlacement.Declaration (info, expression), taille)
  | _ -> failwith "Une declaration doit contenir une InfoVar"

let rec analyse_placement_instruction dep base instruction = 
  match instruction with 
  | AstType.Declaration (info, expression) -> placer_declaration dep base info expression
  | AstType.Affectation (info, expression) -> (AstPlacement.Affectation (info, expression), 0)
  | AstType.AffichageInt expression -> (AstPlacement.AffichageInt expression, 0)
  | AstType.AffichageRat expression -> (AstPlacement.AffichageRat expression, 0)
  | AstType.AffichageBool expression -> (AstPlacement.AffichageBool expression, 0)
  | AstType.Conditionnelle (condition, bloc_then, bloc_else) ->
    let nouveau_then = analyse_placement_bloc dep base bloc_then in
    let nouveau_else = analyse_placement_bloc dep base bloc_else in
    (AstPlacement.Conditionnelle (condition, nouveau_then, nouveau_else), 0)
  | AstType.TantQue (condition, bloc) ->
    let nouveau_bloc = analyse_placement_bloc dep base bloc in
    (AstPlacement.TantQue (condition, nouveau_bloc), 0)
  | AstType.Retour (expression, info) ->
    begin
      match info with
      | InfoFun f -> 
        let taille_retour = getTaille f.typ in
        let taille_parametres =  List.fold_left
                                  (fun total typ -> total + getTaille typ)
                                  0
                                  f.params
        in
        (AstPlacement.Retour (expression, taille_retour, taille_parametres), 0)
      | _ -> failwith "Une retour doit etre associe a une fonction"
    end
    
and analyse_placement_bloc dep base instructions = 
  match instructions with
  | [] -> ([], 0)
  | instruction::suite ->
    let (nouvelle_instruction, taille_instruction) = analyse_placement_instruction dep base instruction in
    let (nouvelle_suite, taille_suite) = analyse_placement_bloc (dep + taille_instruction) base suite in
    (nouvelle_instruction::nouvelle_suite, taille_instruction + taille_suite)

let rec placer_parametres parametres = 
  match parametres with
  | [] -> 0
  | info::suite -> 
    let taille_suite = placer_parametres suite in
    match info with
    | InfoVar v ->
      let taille = getTaille v.typ in
      let taille_totale = taille_suite + taille in
      modifier_adresse_variable (-taille_totale) "LB" info;
      taille_totale
    | _ -> failwith "Un parametre doit contenir une InfoVar"

let analyse_placement_fonction (AstType.Fonction (info, parametres, bloc)) = 
  let _ = placer_parametres parametres in
  let nouveau_bloc = analyse_placement_bloc 3 "LB" bloc in
  AstPlacement.Fonction (info, parametres, nouveau_bloc)

let analyser (AstType.Programme (fonctions, bloc)) = 
  let nouvelles_fonctions = List.map analyse_placement_fonction fonctions in
  let noveau_bloc = analyse_placement_bloc 0 "SB" bloc in
  AstPlacement.Programme (nouvelles_fonctions, noveau_bloc)
