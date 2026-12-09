open Passe

(** Foncteur de définition d'un compilateur comme l'enchaînement de
    quatre passes (gestion des identifiants, typage, placement mémoire
    génération de code). Chaque passe prend en entrée le type de
    sortie de la passe précédente.
    La dernière passe doit renvoyer une chaîne de caractères (le code généré)
*)
module Compilateur (Ptds:Passe) 
                    (Ptype:Passe with type t1 = Ptds.t2) 
                    (Pdep:Passe with type t1 = Ptype.t2) 
                    (Pcode:Passe with type t1 = Pdep.t2 and type t2 = string) =
struct
  
  type t1 = Ptds.t1
  type t2 = string

  (** Exécution des 3 première passes (compilation sans génération de code)
      [calculer_placement ast] est l'AST obtenu après les 3 premières
      passes de la compilation : la gestion des identifiants, le typage et
      le placement mémoire ; sans la génération finale du code TAM.
      Permet de vérifier que le programme RAT est correct, bien typé et
      d'obtenir le placement mémoire des variables.

      Nécessaire pour les tests de la passe de placement mémoire
      @param [ast : t1] : AST syntaxique du programme à compiler *)
  let calculer_placement (ast : t1) : Pdep.t2 = 
    let tast = Ptds.analyser ast in
    let tyast = Ptype.analyser tast in
    let past = Pdep.analyser tyast in
    past


  (** Compilation complète
      [analyser ast] compile complètement l'AST syntaxique [ast]
      @param [ast : t1] : AST syntaxique du programme à compiler *)
  let analyser (ast : t1) : t2 =
    let tast = Ptds.analyser ast in
    let tyast = Ptype.analyser tast in
    let past = Pdep.analyser tyast in
    let code = Pcode.analyser past in
    code
end


(* Compilateurs intermédiaires *)


(* Compilateur créant l'AST *)
(*
module CompilateurRat = Compilateur (PasseTdsNop) (PasseTypeNop) (PassePlacementNop) (PasseCodeNop)
*)

(* + passe de résolution des identifiants *)
(* module CompilateurRat = Compilateur (PasseTdsRat) (PasseTypeNop) (PassePlacementNop) (PasseCodeNop) *)

(* + passe de typage *)

module CompilateurRat = 
  Compilateur
    (PasseTdsRat)
    (PasseTypeRat)
    (PassePlacementRat)
    (PasseCodeRatToTam)


(* + passe de placement mémoire *)
(*
module CompilateurRat = Compilateur (PasseTdsRat) (PasseTypeRat) (PassePlacementRat) (PasseCodeNop)
*)

(* + passe de génération de code -> compilateur complet *)
(*
module CompilateurRat = Compilateur (PasseTdsRat) (PasseTypeRat) (PassePlacementRat) (PasseCodeRatToTam)
*)


open Lexing


(** Affichage du message d'erreur
    [report_error lexbuf msg] affiche le message d'erreur [msg] à l'état
    défini par le buffer lexical [lexbuf]
    @param [lexbuf : Lexing.lexbuf] : Buffer lexical décrivant l'état du lexer à
      la déctection de l'erreur
    @param [msg: string] : message d'erreur à afficher *)
let report_error (lexbuf : Lexing.lexbuf) (msg : string) : unit =
 let (b,e) = (lexeme_start_p lexbuf, lexeme_end_p lexbuf) in
 let fc = b.pos_cnum - b.pos_bol + 1 in
 let lc = e.pos_cnum - b.pos_bol + 1 in
  Printf.eprintf "File \"%s\", line %d, characters %d-%d: %s\n" b.pos_fname b.pos_lnum fc lc msg


(** Compilation d'un fichier RAT en code TAM
    [compiler ratfile] est le code TAM généé par la compilation du code RAT
    contenu par le fichier [ratfile]
    @param [ratfile : string] : nom du fichier RAT à compiler
    @raise [Lexer.Error] si erreur lexicale dans le fichier
    @raise [Parser.Error] si erreur syntaxique dans le fichier
    @raise : autre erreur de compilation (mauvaise utilisation d'identifiant,
      erreur de type...) *)
let compiler ratfile =
  let input = open_in ratfile in
  let filebuf = Lexing.from_channel input in
  try
    let ast = Parser.main Lexer.token filebuf in
    "; " ^ ratfile ^ "\n" ^ (CompilateurRat.analyser ast)
  with
  | Lexer.Error _ as e ->
      report_error filebuf "lexical error (unexpected character).";
      raise e
  | Parser.Error as e->
      report_error filebuf "syntax error.";
      raise e

(** Compilation d'un fichier RAT vers un fichier TAM
    [compilerVersFichier ratfile tamfile] compile le code RAT contenu par
    le fichier [ratfile] est écrit le code TAM généré dans le fichier [tamfile]
    @param [ratfile : string] : nom du fichier RAT à compiler
    @param [tamfile : string] : nom du fichier TAM à générer *)
let compilerVersFichier ratfile tamfile =
   let tamcode = compiler ratfile in
   let chan = open_out tamfile in
   output_string chan tamcode;
   close_out chan
