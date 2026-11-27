(* Fonctions de service pour générer des instructions TAM. *)

let load (taille : int) (dep : int) (reg : string) : string =
  (* LOAD (int) int[reg] *)
  "LOAD (" ^ (string_of_int taille) ^ ") " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let loada (dep : int) (reg : string) : string =
  (* LOADA int[reg] *)
  "LOADA " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let loada_label (label : string) : string =
  (* LOADA label *)
  "LOADA " ^ label ^ "\n"

let loadi (taille : int) : string =
  (* LOADI (int) *)
  "LOADI (" ^ (string_of_int taille) ^ ")\n"

let loadl_int (v : int) : string =
  (* LOADI (int) *)
  "LOADL " ^ (string_of_int v) ^ "\n"

let loadl_string (v : string) : string =
  (* LOADL string *)
  "LOADL \"" ^ v ^ "\"\n"

let loadl_char (c : char) : string =
  (* LOADL char *)
  "LOADL '" ^ (String.make 1 c) ^ "'\n"

let store (taille : int) (dep : int) (reg : string) : string =
  (* STORE (int) int[reg] *)
  "STORE (" ^ (string_of_int taille) ^ ") " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let storei (taille : int) : string =
  (* STOREI (int) *)
  "STOREI (" ^ (string_of_int taille) ^ ")\n"

let call_adr (link : string) (dep : int) (reg : string) : string =
  (* CALL (reg) int[reg] *)
  "CALL (" ^ link ^ ") " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let call (link : string) (label : string) : string =
  (* CALL (reg) label *)
  "CALL (" ^ link ^ ") " ^ label ^ "\n"

(* CALLI *)
let calli : string = "CALLI\n"

let return (tret : int) (tparam : int) : string =
  (* RETURN (int) int *)
  "RETURN (" ^ (string_of_int tret) ^ ") " ^ (string_of_int tparam) ^ "\n"

let subr (label : string) : string =
  (* SUBR label *)
  "SUBR " ^ label ^ "\n"

let push (n : int) : string =
  (* PUSH int *)
  "PUSH " ^ (string_of_int n) ^ "\n"

let pop (tret : int) (tloc : int) : string =
  (* POP (int) int *)
  "POP (" ^ (string_of_int tret) ^ ") " ^ (string_of_int tloc) ^ "\n"

let jump_adr (dep : int) (reg : string) : string =
  (* JUMP int[reg] *)
  "JUMP " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let jump (label : string) : string =
  (* JUMP label *)
  "JUMP " ^ label ^ "\n"

(* JUMPI *)
let jumpi : string = "JUMPI\n"

let jumpif_adr (v : int) (dep : int) (reg : string) : string =
  (* JUMPIF (int) int[reg] *)
  "JUMPIF (" ^ (string_of_int v) ^ ") " ^ (string_of_int dep) ^ "[" ^ reg ^ "]\n"

let jumpif (v : int) (label : string) : string =
  (* JUMPIF (int) label *)
  "JUMPIF (" ^ (string_of_int v) ^ ") " ^ label ^ "\n"

(* HALT *)
let halt : string = "HALT\n"

(* label *)
let label (l : string) : string = l ^ "\n"
