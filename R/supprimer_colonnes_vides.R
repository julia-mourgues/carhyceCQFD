#' Supprimer les colonnes vides générées lors de l'import
#'
#' Certains fichiers CSV exportés depuis CARHYCE peuvent contenir des
#' séparateurs supplémentaires (`;`) produisant des colonnes artificielles
#' lors de la lecture avec `data.table::fread()`.
#'
#' Cette fonction identifie les colonnes créées automatiquement par
#' `fread()` (nommées `V1`, `V2`, `V3`, etc.) et les supprime lorsqu'elles
#' sont entièrement vides.
#'
#' Une colonne est supprimée uniquement si :
#' \itemize{
#'   \item son nom correspond au format `V1`, `V2`, `V3`, ... ;
#'   \item elle ne contient que des valeurs manquantes (`NA`) ou des chaînes
#'   de caractères vides (`""`).
#' }
#'
#' @param dt Objet de type `data.table`.
#'
#' @return Un objet `data.table` dont les colonnes vides ont été supprimées.
#'
#' @keywords internal
#' @noRd



supprimer_colonnes_vides <- function(dt) {

  # Pour chaque colonne du tableau, détermine si elle doit être supprimée
  cols_a_supprimer <- base::sapply(names(dt), function(col) {

    # Vérifie si le nom de la colonne correspond à un nom généré
    # automatiquement par fread() : V1, V2, V3, ..
    nom_auto <- base::grepl("^V[0-9]+$", col)

    # Vérifie que toutes les valeurs de la colonne sont vides :
    # - NA
    # - chaîne de caractères vide ("")
    colonne_vide <- base::all(
      base::is.na(dt[[col]]) |
        dt[[col]] == ""
    )

    # La colonne sera supprimée uniquement si :
    # - son nom est du type V1, V2, ...
    # - et qu'elle est entièrement vide
    nom_auto && colonne_vide
  })

  # Conservation des colonnes qui ne sont pas à supprimer
  # (!cols_a_supprimer inverse le vecteur logique)
  dt[, !cols_a_supprimer, with = FALSE]
}
