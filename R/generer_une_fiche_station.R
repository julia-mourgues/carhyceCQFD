#' Générer une fiche de mise en qualité pour une station
#'
#' @param code_station Code SANDRE de la station.
#' @param table_ope_transect_point Table opérations-transects-points.
#' @param table_transect_facies_berge Table faciès et berges.
#' @param table_granulo Table de granulométrie.
#' @param region_etude Région étudiée.
#' @param structure_etude Structure responsable.
#' @param auteurs_etude Auteur(s) de la fiche.
#' @param output_file Nom du fichier HTML produit.
#' @param output_dir Dossier de sortie.
#'
#' @examples
#' \dontrun{
#' generer_une_fiche_station(
#'  code_station = stations_etude[1],
#'  table_ope_transect_point = Table_ope_transect_point,
#'  table_transect_facies_berge = Table_transect_facies_berge,
#'  table_granulo = Table_granulo,
#'  region_etude = "Normandie",
#'  structure_etude = "DR Normandie",
#'  auteurs_etude = "Julia MOURGUES",
#'  output_dir = tempdir(),
#'  output_file = "test.html")
#' }
#'
#' @export

generer_une_fiche_station <- function(
    code_station,
    table_ope_transect_point,
    table_transect_facies_berge,
    table_granulo,
    region_etude,
    structure_etude,
    auteurs_etude,
    output_file,
    output_dir
) {

  template <- system.file(
    "templates",
    "Template_Fiches_qualite.Rmd",
    package = "carhyceCQFD"
  )

  rmarkdown::render(
    input = template,
    output_format = "html_document",
    output_dir = output_dir,
    output_file = output_file,
    params = list(
      code_station = code_station,
      region = region_etude,
      structure = structure_etude,
      auteurs = auteurs_etude,
      table_ope_transect_point = table_ope_transect_point,
      table_transect_facies_berge = table_transect_facies_berge,
      table_granulo = table_granulo
    ),
    clean = TRUE,
    quiet = TRUE
  )

}
