open Ast
open Type

(** Interface d'affichage des arbres abstraits *)
module type PrinterAst =
sig
  module A:Ast

(** Formattage d'une expression
    [string_of_expression expr] transforme l'AST d'expression [expr] en
    chaîne de caractère
    @param [expr : A.expression] : AST d'expression à formatter *)
val string_of_expression : A.expression -> string

(** Formattage d'une instruction
    [string_of_instruction instr] transforme l'AST d'instruction [instr]
    en chaîne de caractère
    @param [instr : A.instruction] : AST d'instruction à formatter *)
val string_of_instruction : A.instruction -> string

(** Formattage d'une fonction
    [string_of_fonction f] transforme l'AST de fonction [f] en chaîne
    de caractère
    @param [f : A.fonction] : AST de fonction à formatter *)
val string_of_fonction : A.fonction -> string

(** Formattage d'un programme
    [string_of_programme p] transforme l'AST de programme [p] en chaîne
    de caractère
    @param [p : A.programme] : AST de programme à formatter *)
val string_of_programme : A.programme -> string

(** Affichage de l'AST
    [print_programme p] affichage l'AST de programme [p]
    @param [p : A.programme] : AST de programme à afficher *)
val print_programme : A.programme -> unit

end

(** Module d'affichage des AST issus de la phase d'analyse syntaxique *)
module PrinterAstSyntax : PrinterAst with module A = AstSyntax =
struct

  module A = AstSyntax
  open A

  (** Formattage d'un opérateur unaire
      [string_of_unaire op] transforme l'opérateur unaire [op] de
      l'AST syntaxique en chaîne de caractère
      @param [op : AstSyntax.unaire] : opérateur unaire à formatter *)
  let string_of_unaire op =
    match op with
    | Numerateur -> "num "
    | Denominateur -> "denom "
    
  (** Formattage d'un opérateur binaire
      [string_of_binaire op] transforme l'opérateur binaire [op] de
      l'AST syntaxique en chaîne de caractère
      @param [op : AstSyntax.binaire] : opérateur binaire à formatter *)
  let string_of_binaire b =
    match b with
    | Fraction -> "/ " (* not used *)
    | Plus -> "+ "
    | Mult -> "* "
    | Equ -> "= "
    | Inf -> "< "

  (* Conversion des expressions *)
  let rec string_of_expression e =
    match e with
    | AppelFonction (n,le) -> "call "^n^"("^((List.fold_right (fun i tq -> (string_of_expression i)^tq) le ""))^") "
    | Ident n -> n^" "
    | Booleen b -> if b then "true " else "false "
    | Entier i -> (string_of_int i)^" "
    | Unaire (op,e1) -> (string_of_unaire op) ^ (string_of_expression e1)^" "
    | Binaire (b,e1,e2) ->
        begin
          match b with
          | Fraction -> "["^(string_of_expression e1)^"/"^(string_of_expression e2)^"] "
          | _ -> (string_of_expression e1)^(string_of_binaire b)^(string_of_expression e2)^" "
        end

  (* Conversion des instructions *)
  let rec string_of_instruction i =
    match i with
    | Declaration (t, n, e) -> "Declaration  : "^(string_of_type t)^" "^n^" = "^(string_of_expression e)^"\n"
    | Affectation (n,e) ->  "Affectation  : "^n^" = "^(string_of_expression e)^"\n"
    | Constante (n,i) ->  "Constante  : "^n^" = "^(string_of_int i)^"\n"
    | Affichage e ->  "Affichage  : "^(string_of_expression e)^"\n"
    | Conditionnelle (c,t,e) ->  "Conditionnelle  : IF "^(string_of_expression c)^"\n"^
                                  "THEN \n"^((List.fold_right (fun i tq -> (string_of_instruction i)^tq) t ""))^
                                  "ELSE \n"^((List.fold_right (fun i tq -> (string_of_instruction i)^tq) e ""))^"\n"
    | TantQue (c,b) -> "TantQue  : TQ "^(string_of_expression c)^"\n"^
                                  "FAIRE \n"^((List.fold_right (fun i tq -> (string_of_instruction i)^tq) b ""))^"\n"
    | Retour (e) -> "Retour  : RETURN "^(string_of_expression e)^"\n"

  (* Conversion des fonctions *)
  let string_of_fonction (Fonction(t,n,lp,li)) = (string_of_type t)^" "^n^" ("^((List.fold_right (fun (t,n) tq -> (string_of_type t)^" "^n^" "^tq) lp ""))^") = \n"^
                                        ((List.fold_right (fun i tq -> (string_of_instruction i)^tq) li ""))^"\n"

  (* Conversion d'un programme Rat *)
  let string_of_programme (Programme (fonctions, instruction)) =
    (List.fold_right (fun f tq -> (string_of_fonction f)^tq) fonctions "")^
    (List.fold_right (fun i tq -> (string_of_instruction i)^tq) instruction "")

  (* Affichage d'un programme Rat *)
  let print_programme programme =
    print_string "AST : \n";
    print_string (string_of_programme programme);
    flush_all ()

end
