#' Générer un graphique des faciès par transect et par opération
#'
#' Cette fonction produit un graphique interactif permettant de visualiser
#' la répartition des faciès simplifiés (FSI) et affinés (FAF) le long des
#' transects pour l'ensemble des opérations réalisées sur une station.
#'
#' Les faciès sont représentés sous forme de tuiles colorées et organisés
#' par opération et par type de classification des faciès.
#'
#' @param data Data frame contenant les données de faciès.
#' @param id_station Code SANDRE de la station à représenter.
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_facies(data = donnees_facies,
#'              id_station = "1234567")
#' }
#'
#' @keywords internal
#' @noRd
graph_facies <- function (data,
                          id_station){

  #préparer les données
  table_facies <- data |>
    dplyr::filter(.data$Code_station_SANDRE==id_station) |>
    dplyr::mutate(OPE_DATE_REALISATION = base::as.Date(.data$OPE_DATE_REALISATION, format = "%d/%m/%Y"),
                  TRA_NUM= base::as.numeric(.data$TRA_NUM),
                  label = base::paste0("OPE_ID: ", .data$OPE_ID)) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$SME_LB_STATION_MESURE_EAUX_SURFACE,
      .data$SME_CD_DEPARTEMENT,
      .data$OPE_ID,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$code_pt_prelevement,
      .data$OPE_DATE_REALISATION,
      .data$TRA_ID,
      .data$TRA_NUM,
      .data$label,
      .data$FSI_LIBELLE,
      .data$FAF_LIBELLE) |>
    tidyr::pivot_longer(
      cols = c("FSI_LIBELLE","FAF_LIBELLE"),
      names_to = "Type_facies",
      values_to = "valeur_facies") |>
    dplyr::arrange(.data$OPE_DATE_REALISATION, .data$TRA_NUM)|>  #mettre dans l'ordre croissant de num\u00e9ro d'opération
    dplyr::mutate(
      Type_facies= dplyr::case_when(
        .data$Type_facies=="FSI_LIBELLE" ~"Faci\u00e8s simplifi\u00e9",
        .data$Type_facies=="FAF_LIBELLE" ~"Faci\u00e8s affin\u00e9",
        TRUE ~ .data$Type_facies
      ),
      label = base::factor(
        .data$label,
        levels = base::unique(.data$label))
    )|>
    dplyr::distinct()

  #compter le nombre d'opérations
  stat_ope <- table_facies |>
    dplyr::select(.data$OPE_ID) |>
    dplyr::distinct() |>
    dplyr::summarise(n_ope = dplyr::n_distinct(.data$OPE_ID))

  #objet permettant de maîtriser la hauteur de la figure
  param_height_svg <- stat_ope$n_ope * 1.8

  #objet permettant de maîtriser les graduations de l'axe x
  max_TRA <- suppressWarnings(
    max(table_facies$TRA_NUM, na.rm = TRUE)
  )

  if (!base::is.finite(max_TRA)) {
    max_TRA <- 1
  }

  #graphique
  graph_facies<- ggplot2::ggplot() +
    #tuiles interractives
    ggiraph::geom_tile_interactive(
      data = table_facies,
      ggplot2::aes(
        x = .data$TRA_NUM,
        y=0,
        fill = .data$valeur_facies,
        tooltip = paste0(
          "ope_id: ",
          .data$OPE_ID,
          "<br>",
          "code_ppt: ",
          .data$code_pt_prelevement,
          "<br>",
          "ope_date: ",
          .data$OPE_DATE_REALISATION,
          "<br>",
          "Num\u00e9ro de transect: ",
          .data$TRA_NUM,
          "<br>",
          .data$Type_facies, ": ",
          .data$valeur_facies,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")
      ),
      height = 0.15,
      colour = "lightgrey"
    ) +
    #définir les couleurs associées aux faciès
    ggplot2::scale_fill_manual(
      values = c(
        "Mouille" = "navy",
        "Fosse de dissipation"   = "#08519C",
        "Mouille de concavit\u00e9"   = "#2171B5",
        "Fosse d\'affouillement"  = "#4292C6",
        "Plat lentique" = "#1e88e5",
        "Plat courant" = "#26c6da",
        "Radier rapide" = "#80deea",
        "Chenal lentique"        = "#08306B",
        "Chenal lotique"         = "#41B6C4",
        "Radier"                 = "#7FCDBB",
        "Rapide"                 = "#2CA25F",
        "Cascade"                = "#7B3294",
        "Chute"                  = "#B2182B",
        "Non Renseign\u00e9" = "grey"
      ),
      na.value = NA,
      na.translate = FALSE
    )+
    ggplot2::facet_grid(label~Type_facies,
                        switch = "y")+
    ggplot2::scale_x_continuous(
      breaks = base::seq(
        from = 1,
        to = max_TRA,
        by = 2
      )
    )+
    #mise en forme générale
    ggplot2::theme_bw() +
    ggplot2::labs(
      x="Num\u00e9ro de transect",
      y="",
      fill="Faci\u00e8s",
      title="R\u00e9partition des faci\u00e8s simplifi\u00e9s et affin\u00e9s le long des transects, pour chaque op\u00e9ration.")+

    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      strip.text = ggplot2::element_text(size = 10, face = "bold"),
      panel.grid.major.x = ggplot2::element_line(
        colour = "grey80",
        linetype = "dashed"
      ),
      panel.grid.major.y = ggplot2::element_blank(),
      legend.position="right",
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      legend.text=ggplot2::element_text(size=9),
      legend.title=ggplot2::element_text(size=10, face="bold")
    )

  #afficher le graphique
  ggiraph::girafe(
    ggobj = graph_facies,
    width_svg = 11,
    height_svg = param_height_svg
  )
}
