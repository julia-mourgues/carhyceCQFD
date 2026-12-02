#' Générer un tableau des remarques associées aux transects
#'
#' Fonction interne permettant de produire un tableau interactif recensant
#' les remarques saisies lors des relevés de transects.
#'
#' Seuls les transects pour lesquels une remarque est renseignée sont
#' conservés.
#'
#' @param data Table contenant les données CARHYCE.
#' @param id_station Code SANDRE de la station.
#'
#' @return Un objet `DT::datatable`.
#'
#' @keywords internal
#' @noRd
table_remarques_transect <- function(data, id_station){

  remarques <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station,
      base::trimws(.data$TRA_REMARQUES) != ""
    ) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_DATE_REALISATION,
      .data$TRA_NUM,
      .data$TRA_REMARQUES
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      OPE_DATE_REALISATION = base::as.Date(
        .data$OPE_DATE_REALISATION,
        format = "%d/%m/%Y"
      ),
      TRA_NUM = base::as.numeric(.data$TRA_NUM)
    ) |>
    dplyr::arrange(
      .data$Code_station_SANDRE,
      .data$OPE_DATE_REALISATION,
      .data$TRA_NUM
    )

  DT::datatable(
    remarques,
    rownames = FALSE,
    options = list(
      pageLength = 10,
      lengthChange = FALSE
    ),
    colnames = c(
      "code_station",
      "point_prelevement",
      "ope_id",
      "ope_date",
      "transect",
      "remarques"
    ),
    caption = htmltools::tags$caption(
      style = base::paste(
        "caption-side: top;",
        "text-align: center;",
        "color: #000000;",
        "font-size: 18px;",
        "font-weight: bold;"),
      "Remarques concernant les transects"
    )
  )
}
