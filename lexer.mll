{
  open Parser
  open Lexing

  exception Error of string

  (** Erreur lexicale
      [error lexbuf] lève une erreur [Lexing.Error msg] en générant
      le message [msg] à partir des données du buffer lexical [lexbuf]
      @param [luxbuf : Lexing.lexbuf] : buffer lexical *)
  let error (lexbuf : lexbuf) : 'a =
    raise (Error ("Unexpected char: " ^ lexeme lexbuf ^ " at "
                  ^ string_of_int (lexeme_start lexbuf) ^ "-"
                  ^ string_of_int (lexeme_end lexbuf)))

  (** Génération de token Identifiant
      [ident id] génère un token [ID id], si et seulement [id] n'est pas
      un mot réservé. Sinon [ident id] est le token correspondant au mot
      réservé.
      @param [id : string] : identifiant *)
  let ident : string -> token =
    let kws = Hashtbl.create 16 in
    List.iter (fun (kw, token) -> Hashtbl.add kws kw token)
      [
        "const",   CONST;
        "print",   PRINT;
        "if",      IF;
        "else",    ELSE;
        "while",   WHILE;
        "bool",    BOOL;
        "int",     INT;
        "rat",     RAT;
        "num",     NUM;
        "denom",   DENOM;
        "true",    TRUE;
        "false",   FALSE;
        "return",  RETURN
      ];
    fun (id : string) ->
      match Hashtbl.find_opt kws id with
      | Some kw -> kw
      | None -> ID id
}

rule token = parse
  (* ignore les sauts de lignes mais les compte quand même *)
| '\n'         { new_line lexbuf; token lexbuf }
  (* ignore les espaces et tabulations *)
| [' ' '\t']   { token lexbuf }
  (* ignore les commentaires *)
| "//"[^'\n']* { token lexbuf }

(* caractères spéciaux de RAT *)
| ","          { VIRG }
| ";"          { PV }
| "{"          { AO }
| "}"          { AF }
| "("          { PO }
| ")"          { PF }
| "="          { EQUAL }
| "["          { CO }
| "]"          { CF }
| "/"          { SLASH }
| "+"          { PLUS }
| "*"          { MULT }
| "<"          { INF }

(* constantes entières *)
| ("-")?['0'-'9']+ as i
               { ENTIER (int_of_string i) }
(* identifiants et mots-clefs *)
| ['a'-'z'](['A'-'Z''a'-'z''0'-'9']|"-"|"_")* as n
               { ident n }

(* fin de lecture *)
| eof          { EOF }
(* entrée non reconnue *)
| _            { error lexbuf }
