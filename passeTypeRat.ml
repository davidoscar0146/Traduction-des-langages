open Ast
open Tds
open Type
open Exceptions

type t1 = AstTds.programme
type t2 = AstType.programme

let rec analyse_type_expression (expr : AstTds.expression) : AstType.expression * typ =
  match expr with
  | AstTds.Entier n                   -> (AstType.Entier n, Int)
  | AstTds.Booleen b                  -> (AstType.Booleen b, Bool)
  | AstTds.Ident info                 ->
    begin
      match info with
      | InfoVar v -> (AstType.Ident info, v.typ)
      | _ -> failwith "Identifiant invalide"
    end
  | AstTds.Unaire (op, e)             -> 
    let (ne, te) = analyse_type_expression e in
    if est_compatible te Rat then (AstType.Unaire (op, ne), Int)
    else raise (TypeInattendu (te, Rat))
  | AstTds.Binaire (op, e1, e2)       ->
    let (ne1, t1) = analyse_type_expression e1 in
    let (ne2, t2) = analyse_type_expression e2 in
    let (nop, tr) = 
      match (op, t1, t2) with
      | (AstSyntax.Fraction, Int, Int)  -> (AstType.Fraction, Rat)
      | (AstSyntax.Plus, Int, Int)      -> (AstType.PlusInt, Int)
      | (AstSyntax.Plus, Rat, Rat)      -> (AstType.PlusRat, Rat)
      | (AstSyntax.Mult, Int, Int)      -> (AstType.MultInt, Int)
      | (AstSyntax.Mult, Rat, Rat)      -> (AstType.MultRat, Rat)
      | (AstSyntax.Equ, Int, Int)       -> (AstType.EquInt, Bool)
      | (AstSyntax.Equ, Bool, Bool)     -> (AstType.EquBool, Bool)
      | (AstSyntax.Inf, Int, Int)       -> (AstType.Inf, Bool)
      | _                               -> raise (TypeBinaireInattendu (op, t1, t2))
    in
    (AstType.Binaire (nop, ne1, ne2), tr)
  | AstTds.AppelFonction (info, lp)   ->
    begin
      match info with
      | InfoFun f ->
        let nlp = List.map analyse_type_expression lp in
        let expressions = List.map fst nlp in
        let types = List.map snd nlp in
        if est_compatible_list types f.params then (AstType.AppelFonction (info, expressions), f.typ)
        else raise (TypesParametresInattendus (types, f.params))
      | _         -> failwith "Appel de fonction invalide"
    end 

let rec analyse_type_instruction (i : AstTds.instruction) : AstType.instruction =
  match i with
  | AstTds.Declaration (t, info, e)   ->
    let (ne, te) = analyse_type_expression e in
    if est_compatible te t then
      begin
        modifier_type_variable t info;
        AstType.Declaration (info, ne)
      end
    else raise (TypeInattendu (te, t))
  | AstTds.Affectation (info, e)      ->
    let (ne, te) = analyse_type_expression e in
    begin
      match info with
      | InfoVar v ->
          if est_compatible te v.typ then
            AstType.Affectation (info, ne)
          else raise (TypeInattendu (te, v.typ))
      | _         -> failwith "Affectation invalide"
    end
  | AstTds.Affichage e                ->
    let (ne, te) = analyse_type_expression e in
    begin
      match te with
      | Int       -> AstType.AffichageInt ne
      | Rat       -> AstType.AffichageRat ne
      | Bool      -> AstType.AffichageBool ne
      | Undefined -> failwith "Type indéfini"
    end
  | AstTds.Conditionnelle (e, b1, b2) ->
    let (ne, te) = analyse_type_expression e in
    if est_compatible te Bool then
      let nb1 = analyse_type_bloc b1 in
      let nb2 = analyse_type_bloc b2 in
      AstType.Conditionnelle (ne, nb1, nb2)
    else raise (TypeInattendu (te, Bool))
  | AstTds.TantQue (e, b)             ->
    let (ne, te) = analyse_type_expression e in
    if est_compatible te Bool then
      let nb = analyse_type_bloc b in
      AstType.TantQue (ne, nb)
    else raise (TypeInattendu (te, Bool))
  | AstTds.Retour (e, info)           ->
    let (ne, te) = analyse_type_expression e in
    begin
      match info with
      | InfoFun f ->
        if est_compatible te f.typ then AstType.Retour (ne, info)
        else raise (TypeInattendu (te, f.typ))
      | _         -> failwith "Retour invalide"
    end

and analyse_type_bloc
    (b : AstTds.bloc)
    : AstType.bloc =
  List.map analyse_type_instruction b

let analyse_type_fonction (AstTds.Fonction (t, info, lp, li)) : AstType.fonction =
  let types = List.map fst lp in
  modifier_type_fonction t types info;
  let nlp = List.map
              (fun (tp, infop) ->
                modifier_type_variable tp infop;
                infop
              ) lp in
  let nli = analyse_type_bloc li in
  AstType.Fonction (info, nlp, nli)

let analyser (AstTds.Programme (fonctions, prog)) : AstType.programme = 
  let nf = List.map analyse_type_fonction fonctions in
  let np = analyse_type_bloc prog in
  AstType.Programme (nf, np)