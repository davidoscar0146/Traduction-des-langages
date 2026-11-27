(** Génération d'étiquette TAM
    [getEtiquette ()] génère une étiquette unique pouvant être utilisée
    dans la génération du code TAM *)
val getEtiquette : unit -> string

(** Génération de l'entête TAM
    [getEntete ()] est le code TAM correspondant à l'entête nécessaire
    à chaque fichier TAM *)
val getEntete : unit -> string

(** Écriture du fichier TAM
    [ecrireFichier nom code] crée un fichier [nom] contenant le code [code]
    Erreur si le fichier ne peut pas être écrit (nom invalide, permissions insuffisantes)
    @param [nom : string] : Nom du fichier à écrire
    @param [code : string] : Code à écrire dans le fichier *)
val ecrireFichier : string -> string -> unit
