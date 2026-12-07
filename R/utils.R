#' @importFrom rlang .data
NULL

#' Nettoyer un texte pour l'utiliser dans un nom de fichier
#'
#' @keywords internal
#' @noRd

nom_fichier_valide <- function(x) {

  x <- gsub("&#39;", "\'", x)
  x <- gsub("&apos;", "\'", x)
  x <- gsub("&amp;", "et", x)

  x <- gsub(
    "[\\\\/:*?\"<>|\']",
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

#' Vérifier que la carte peut être produite et éviter un echec
#'
#' @keywords internal
#' @noRd
#' @keywords internal
#' @noRd

carte_station_securisee <- function(
    Table_ope_transect_point,
    code_station
) {

  tryCatch(

    {

      coord_ppt <- table_coord_ppt(
        Table_ope_transect_point,
        code_station
      )

      carte_station(coord_ppt)

    },

    error = function(e) {

      htmltools::div(

        class = "alerte-orange",

        paste(
          "\u26a0 Carte non g\u00e9n\u00e9r\u00e9e :",
          e$message
        )

      )

    }

  )

}
