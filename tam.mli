(* Fonctions de service pour générer des instructions TAM. *)

(*
LOAD (int) int[reg]
LOADA int[reg]
LOADA label
LOADI (int)
LOADL int
LOADL "chaîne"
LOADL 'caractère'
STORE (int) int[reg]
STOREI (int)
CALL (reg) int[reg]
CALL (reg) label
CALLI
RETURN (int) int
SUBR label
PUSH int
POP (int) int
JUMP int[reg]
JUMP label
JUMPI
JUMPIF (int) int[reg]
JUMPIF (int) label
HALT
label
*)

(** Génération instruction TAM LOAD
    [load taille dep base] génère l'instruction TAM :
      "LOAD (%n) %n[%s]"
    en formattant le premier %n avec l'entier [taille],
    le deuxième %n avec l'entier [dep], et le %s avec la chaîne [base].
    @param [taille : int] : le nombre de blocs mémoire à charger
    @param [dep : int] : le déplacement de l'adresse mémoire à charger
    @param [base : string] : la base du registre de l'adresse mémoire à charger *)
val load : int -> int -> string -> string

(** Génération instruction TAM LOADA avec une adresse mémoire
    [loada dep base] génère l'instruction TAM :
      "LOADA %n[%s]"
    en formattant le %n avec l'entier [dep], et le %s avec la chaîne [base].
    @param [dep : int] : le déplacement de l'adresse mémoire à mettre sur la pile
    @param [base : string] : la base du registre de l'adresse mémoire à mettre sur la pile *)
val loada : int -> string -> string

(** Génération instruction TAM LOADA avec une étiquette
    [loada label] génère l'instruction TAM :
      "LOADA %s"
    le %s avec la chaîne [label].
    @param [label : string] : l'étiquette dont on veut mettre l'adresse sur la pile *)
val loada_label : string -> string

(** Génération instruction TAM LOADI
    [loadi taille] génère l'instruction TAM :
      "LOADI (%n)"
    en formattant le %n avec l'entier [taille].
    @param [taille : int] : le nombre de blocs mémoire à charger *)
val loadi : int -> string

(** Génération instruction TAM LOADL avec un entier
    [loadl_int n] génère l'instruction TAM :
      "LOADL %n"
    en formattant le %n avec l'entier [n].
    @param [n : int] : l'entier à mettre sur la pile *)
val loadl_int : int -> string

(** Génération instruction TAM LOADL avec une chaîne de caractères
    [loadl_string s] génère l'instruction TAM :
      "LOADL %s"
    en formattant le %s avec la chaîne [s].
    @param [s : string] : la chaîne à mettre sur la pile *)
val loadl_string : string -> string

(** Génération instruction TAM LOADL avec un caractère
    [loadl_char c] génère l'instruction TAM :
      "LOADL %c"
    en formattant le %c avec le caractère [c].
    @param [c : char] : le charactère à mettre sur la pile *)
val loadl_char : char -> string

(** Génération instruction TAM STORE
    [store taille dep base] génère l'instruction TAM :
      "STORE (%n) %n[%s]"
    en formattant le premier %n avec l'entier [taille],
    le deuxième %n avec l'entier [dep], et le %s avec la chaîne [base].
    @param [taille : int] : le nombre de blocs mémoire à sauvegarder en mémoire
    @param [dep : int] : le déplacement de l'adresse mémoire où sauvegarder
    @param [base : string] : la base du registre de l'adresse mémoire où sauvegarder *)
val store : int -> int -> string -> string

(** Génération instruction TAM STOREI
    [storei taille] génère l'instruction TAM :
      "STOREI (%n)"
    en formattant le %n avec l'entier [taille].
    @param [taille : int] : le nombre de blocs mémoire à sauvegarder en mémoire *)
val storei : int -> string

(** Génération instruction TAM CALL avec une adresse
    [call_adr ls dep base] génère l'instruction TAM :
      "LOAD (%s) %n[%s]"
    en formattant le premier %s avec la chaîne [ls],
    le %n avec l'entier [dep], et le deuxième %s avec la chaîne [base].
    @param [ls : string] : la base du lien statique de l'appel
    @param [dep : int] : le déplacement de l'adresse mémoire du code de l'appel
    @param [base : string] : la base du registre de l'adresse mémoire du code de l'appel *)
val call_adr : string -> int -> string -> string

(** Génération instruction TAM CALL avec une étiquette
    [call ls label] génère l'instruction TAM :
      "LOAD (%s) %s"
    en formattant le premier %s avec la chaîne [ls],
    et le deuxième %s avec la chaîne [label].
    @param [ls : string] : la base du lien statique de l'appel
    @param [label : string] : l'étiquette du code de l'appel *)
val call : string -> string -> string

(** Génération instruction TAM CALLI
    [calli] génère l'instruction TAM :   "CALLI"   *)
val calli : string

(** Génération instruction TAM RETURN
    [return tret tparam] génère l'instruction TAM :
      "RETURN (%n) %n"
    en formattant le premier %n avec l'entier [tret],
    et le deuxième %n avec l'entier [tparam].
    @param [tret : int] : la taille de la valeur retourner
    @param [tparam : int] : la taille des paramètres à dépiler *)
val return : int -> int -> string

(** Génération instruction TAM SUBR
    [subr prim] génère l'instruction TAM :
      "SUBR %s"
    en formattant le %s avec la chaîne [prim].
    @param [prim : string] : le nom de la sous-routine appelée *)
val subr : string -> string

(** Génération instruction TAM PUSH
    [push taille] génère l'instruction TAM :
      "PUSH %n"
    en formattant le %n avec l'entier [taille].
    @param [taille : int] : le nombre de blocs mémoire à réserver en haut de la pile *)
val push : int -> string

(** Génération instruction TAM POP
    [POP t1 t2] génère l'instruction TAM :
      "POP (%n) %n"
    en formattant le premier %n avec l'entier [t1],
    et le deuxième %n avec l'entier [t2].
    @param [t1 : int] : le nombre de blocs mémoire à préserver en haut de la pile
    @param [t2 : int] : le nombre de blocs mémoire à dépiler *)
val pop : int -> int -> string

(** Génération instruction TAM JUMP avec adresse
    [jump_adr dep base] génère l'instruction TAM :
      "JUMP %n[%s]"
    en formattant le %n avec l'entier [dep], et le %s avec la chaîne [base].
    @param [dep : int] : le déplacement de l'adresse mémoire du code visé par le saut
    @param [base : string] : la base du registre de l'adresse mémoire du code visé par le saut *)
val jump_adr : int -> string -> string

(** Génération instruction TAM JUMP avec étiquette
    [jump label] génère l'instruction TAM :
      "JUMP %s"
    en formattant le %s avec la chaîne [label].
    @param [label : string] : l'étiquette du code visé par le saut *)
val jump : string -> string

(** Génération instruction TAM JUMPI
    [jumpi] génère l'instruction TAM :   "JUMPI"   *)
val jumpi : string

(** Génération instruction TAM JUMPIF avec adresse
    [jumpif_adr val dep base] génère l'instruction TAM :
      "JUMPIF (%n) %n[%s]"
    en formattant le premier %n avec l'entier [val],
    le deuxième %n avec l'entier [dep], et le %s avec la chaîne [base].
    @param [val : int] : valeur comparée à la tête de pile pour le saut conditionel
    @param [dep : int] : le déplacement de l'adresse mémoire du code visé par le saut
    @param [base : string] : la base du registre de l'adresse mémoire du code visé par le saut *)
val jumpif_adr : int -> int -> string -> string

(** Génération instruction TAM JUMPIF avec étiquette
    [jumpif val label] génère l'instruction TAM :
      "JUMPIF (%n) %s"
    en formattant %n avec l'entier [val], et le %s avec la chaîne [label].
    @param [val : int] : valeur comparée à la tête de pile pour le saut conditionel
    @param [label : string] : l'étiquette du code visé par le saut *)
val jumpif : int -> string -> string

(** Génération instruction TAM HALT
    [halt] génère l'instruction TAM :   "HALT"   *)
val halt : string

(** Génération d'un étiquette
    [label s] génère une étiquette à préfixer à un code TAM
    @param [s : string] : nom de l'étiquette *)
val label : string -> string
