(** Types manipulés dans Rat *)
type typ = Bool | Int | Rat | Undefined

(** Formattage en string des types
    [string_of_type typ] s'évalue en une chaîne de caractère correspondant
    au type [typ]
    @param [typ : typ] : type à formater *)
val string_of_type : typ -> string  

(** Compatibilité des types
    [est_compatible t1 t2] teste que les types [t1] et [t2] sont
    compatibles
    @param [t1 : typ] [t2 : typ] : types dont on veut tester la compatibilité *)
val est_compatible : typ -> typ -> bool

(** Compatibilité de listes de types
    [est_compatible_list l1 l2] teste que les listes types [l1] et [l2]
    sont compatibles
    @param [l1 : typ list] [l2 : typ list] : listes de types dont on veut
      tester la compatibilité *)
val est_compatible_list : typ list -> typ list -> bool

(** Taille en mémoire
    [getTaille typ] est la taille occupée en mémoire par une valeur du
    type [typ]
    @param [typ : typ] : type dont on veut connaître la taille en mémoire *)
val getTaille : typ -> int 
