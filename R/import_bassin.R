#' Importer les fichiers CSV exportés depuis CARHYCE
#'
#' Cette fonction importe l'ensemble des fichiers CSV présents dans un dossier
#' d'export CARHYCE et les retourne sous forme de liste nommée.
#'
#' Chaque fichier est lu avec `data.table::fread()`. Une première tentative
#' est réalisée avec `fill = TRUE` afin de gérer les lignes incomplètes.
#' En cas d'échec, une seconde tentative est effectuée avec `fill = FALSE`.
#'
#' Les noms de colonnes sont nettoyés et les colonnes entièrement vides
#' générées lors de l'import sont supprimées.
#'
#' Le nom attribué à chaque élément de la liste correspond au nom du fichier
#' sans son extension.
#'
#' @param dossier Chemin du dossier contenant les fichiers CSV exportés depuis
#' CARHYCE.
#'
#' @return Une liste nommée de tables importées.
#'
#' @details
#' Les fichiers sont lus avec les paramètres suivants :
#' \itemize{
#'   \item séparateur : `;`
#'   \item séparateur décimal : `.`
#'   \item encodage : `Latin-1`
#'   \item toutes les colonnes sont importées comme caractères
#' }
#'
#' La fonction utilise également `supprimer_colonnes_vides()` afin de supprimer
#' les colonnes créées automatiquement lors de certains imports.
#'
#' @examples
#' \dontrun{
#' tables <- import_bassin("chemin/vers/export_carhyce")
#' }
#'
#' @param dossier Chemin du dossier à importer.
#'
#' @return Une liste nommée d'objets de type `data.table`.
#'
#' @export

import_bassin <- function(dossier) {
  # Recherche de tous les fichiers .csv du dossier
  fichiers <- base::list.files(
    dossier,
    pattern = "\\.csv$",
    #pattern à repérer
    full.names = TRUE # récupérer le chemin complet
  )

  #création d'une liste nommée
  stats::setNames(
    #Lecture successive de chaque fichier .csv
    base::lapply(fichiers, function(f) {
      #nom du fichier sans le chemin, utilisé pour les messages affichés lors de l'import
      nom_fichier <- base::basename(f)

      #tentative de lecture du fichier
      table <- base::tryCatch({
        # Message indiquant la méthode de lecture utilisée
        base::message("Lecture de ",
                      nom_fichier,
                      " : m\u00e9thode avec encoding = \'Latin-1\' et fill=TRUE")

        # Lecture du fichier CSV
        # fill = TRUE permet de compléter les lignes dont le
        # nombre de colonnes est inférieur à celui attendu
        data.table::fread(
          f,
          sep = ";",
          dec = ".",
          colClasses = "character",
          encoding = "Latin-1",
          fill = TRUE
        )
      },
      error = function(e) {
        # Si la lecture précédente échoue,
        # affichage du message d'erreur retourné par fread()
        base::message(
          "Lecture de ",
          nom_fichier,
          " : \u00e9chec m\u00e9thode 1 -> tentative avec fill = FALSE ",
          e$message
        )

        # Nouvelle tentative de lecture sans fill = TRUE
        # Cette étape est nécessaire pour certains fichiers
        # contenant des guillemets mal interprétés par fread()
        data.table::fread(
          f,
          sep = ";",
          dec = ".",
          colClasses = "character",
          encoding = "Latin-1",
          fill = FALSE
        )

      })
      # Suppression des éventuels espaces avant ou après
      # les noms de variables
      data.table::setnames(
        table,
        base::trimws(base::names(table)))

      # Suppression des colonnes générées automatiquement
      # par fread() (V1, V2, V3, ...)
      # lorsqu'elles sont entièrement vides
      table <- supprimer_colonnes_vides(table)

      #retour de la table nettoyée
      table

    }),

    # Attribution du nom de chaque élément de la liste
    # Exemple :
    # OPERATION.csv -> OPERATION
    # TRANSECT.csv -> TRANSECT
    tools::file_path_sans_ext(
      base::basename(fichiers))
  )
}
