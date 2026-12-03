#' @importFrom rlang .data
NULL

#' Nettoyer un texte pour l'utiliser dans un nom de fichier
#'
#' @keywords internal
#' @noRd

nom_fichier_valide <- function(x) {

  x <- gsub("&#39;", "'", x)
  x <- gsub("&apos;", "'", x)
  x <- gsub("&amp;", "et", x)

  x <- gsub(
    "[\\\\/:*?\"<>|']",
    "_",
    x
  )

  x <- gsub(
    "[[:space:]]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  x <- trimws(x)

  x
}
