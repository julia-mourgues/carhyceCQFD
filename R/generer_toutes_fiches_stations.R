#' Générer les fiches de mise en qualité de plusieurs stations
#'
#' Cette fonction génère automatiquement une fiche HTML pour chaque station
#' présente dans `stations_etude`.
#'
#' Les fiches sont rangées dans des sous-dossiers correspondant au département
#' de chaque station.
#'
#' @param stations_etude Vecteur contenant les codes SANDRE des stations.
#' @param table_stations_etude Table contenant les informations générales
#'   des stations.
#' @param table_ope_transect_point Table contenant les données opérations,
#'   transects et points.
#' @param table_transect_facies_berge Table contenant les données faciès
#'   et berges.
#' @param table_granulo Table contenant les données de granulométrie.
#' @param region_etude Région étudiée.
#' @param structure_etude Structure responsable de la génération des fiches.
#' @param auteurs_etude Auteur(s) des fiches.
#' @param dossier_sortie Dossier de sortie des fiches HTML.
#'
#' @return Les fiches HTML sont générées.
#'
#' @examples
#' \dontrun{
#' generer_toutes_fiches_stations(
#'   stations_etude = stations_etude,
#'   table_stations_etude = Table_stations_etude,
#'   table_ope_transect_point = Table_ope_transect_point,
#'   table_transect_facies_berge = Table_transect_facies_berge,
#'   table_granulo = Table_granulo,
#'   region_etude = "Normandie",
#'   structure_etude = "DR Normandie - Service Régional Connaissance",
#'   auteurs_etude = "Julia MOURGUES",
#'   dossier_sortie = "Fiches_stations_2026")
#' }
#'
#' @export
generer_toutes_fiches_stations <- function(
    stations_etude,
    table_stations_etude,
    table_ope_transect_point,
    table_transect_facies_berge,
    table_granulo,
    region_etude,
    structure_etude,
    auteurs_etude,
    dossier_sortie
) {

  # Création du dossier principal
  base::dir.create(
    dossier_sortie,
    recursive = TRUE,
    showWarnings = FALSE
  )

  for (i in base::seq_along(stations_etude)) {

    id <- stations_etude[i]

    lib <- table_stations_etude |>
      dplyr::filter(
        .data$Code_station_SANDRE == id
      ) |>
      dplyr::pull(
        .data$SME_LB_STATION_MESURE_EAUX_SURFACE
      ) |>
      base::unique()

    dept <- table_stations_etude |>
      dplyr::filter(
        .data$Code_station_SANDRE == id
      ) |>
      dplyr::pull(
        .data$SME_CD_DEPARTEMENT
      ) |>
      base::unique()

    dossier_dept <- base::file.path(
      dossier_sortie,
      dept
    )

    # Créer le dossier département si besoin
    base::dir.create(
      dossier_dept,
      recursive = TRUE,
      showWarnings = FALSE
    )

    base::message(
      "Génération de la fiche ",
      i,
      "/",
      length(stations_etude),
      " - Station ",
      id,
      " ",
      lib
    )

    base::tryCatch(

      {

        generer_une_fiche_station(
          code_station = id,
          table_ope_transect_point =
            table_ope_transect_point,
          table_transect_facies_berge =
            table_transect_facies_berge,
          table_granulo =
            table_granulo,
          region_etude =
            region_etude,
          structure_etude =
            structure_etude,
          auteurs_etude =
            auteurs_etude,
          output_dir =
            dossier_dept,
          output_file =
            base::paste0(
              "Station-",
              id,
              "-",
              lib,
              ".html"
            )
        )

        base::message(
          "Fiche créée : Station-",
          id,
          "-",
          lib,
          ".html"
        )

      },

      error = function(e) {

        base::message(
          "ERREUR pour la station ",
          id,
          " : ",
          e$message
        )

        # Supprimer le dossier vide créé inutilement
        if (
          base::length(
            base::list.files(
              dossier_dept,
              all.files = TRUE,
              no.. = TRUE
            )
          ) == 0
        ) {

          base::unlink(
            dossier_dept,
            recursive = TRUE
          )

        }

      }

    )

  }

  invisible(NULL)

}
