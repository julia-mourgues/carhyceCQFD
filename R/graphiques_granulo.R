#' Générer un histogramme des mesures granulométriques par opération
#'
#' Cette fonction produit un graphique interactif permettant de visualiser,
#' pour chaque opération, la distribution des mesures granulométriques
#' obtenues selon la méthode de Wolman.
#'
#' Les valeurs codées `-999` et les valeurs manquantes (`NA`) sont signalées
#' directement dans les facettes concernées. Les opérations pour lesquelles
#' aucune donnée granulométrique n'est disponible sont également signalées
#' dans la fiche HTML.
#'
#' @param data Data frame contenant les données granulométriques.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{label_ope}{Libellé de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{MGR_MESURES}{Valeur granulométrique mesurée.}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_granulo(data = donnees_granulo)
#' }
#'
#' @keywords internal
#' @noRd

graph_granulo <- function(data){

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      label_ope = base::factor(
        .data$label_ope,
        levels = base::unique(.data$label_ope)
      )
    )


  p <- ggplot2::ggplot(
    dplyr::filter(data, .data$MGR_MESURES > -1)) +
    ggiraph::geom_histogram_interactive(
      ggplot2::aes(
        x = .data$MGR_MESURES,
        tooltip = base::paste0(
          "ope_id: ",
          .data$OPE_ID,
          "<br>",
          "code_ppt: ",
          .data$code_pt_prelevement,
          "<br>",
          "ope_date: ",
          .data$OPE_DATE_REALISATION,
          "<br>",
          "valeur_granulo: ",
          .data$MGR_MESURES,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      fill = "steelblue",
      colour = "black"
    )+
    ggplot2::facet_wrap(
      ggplot2::vars(.data$label_ope),
      ncol=2,
      scales = "free",
      drop = FALSE)+
    ggplot2::theme_bw()+
    ggplot2::labs(
      title="Distribution des mesures de granulom\u00e9trie (Wolman) par op\u00e9ration",
      x= "Granulom\u00e9trie",
      y= "Nombre de valeurs")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 10, face = "bold"),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 10, face = "bold"),
      axis.text= ggplot2::element_text(size=9),
      strip.text = ggplot2::element_text(size = 9, face = "bold"),
      legend.text = ggplot2::element_text(size=6.5))

  if(base::any(data$MGR_MESURES == -999, na.rm=TRUE)|
     base::any(base::is.na(data$MGR_MESURES))) {

    annots <- data |>
      dplyr::group_by( .data$label_ope) |>
      dplyr::summarise(
        n_valides = base::sum(.data$MGR_MESURES > -1, na.rm = TRUE),
        n_999 = base::sum(.data$MGR_MESURES == -999, na.rm = TRUE),
        n_NA = base::sum(base::is.na(.data$MGR_MESURES)),
        .groups = "drop"
      ) |>
      dplyr::filter(.data$n_valides > 0,
                    .data$n_999 > 0 | .data$n_NA > 0) |>
      dplyr::mutate(
        x = Inf,
        y = Inf,
        label = base::paste0(
          base::ifelse(.data$n_999 > 0,
                       base::paste0("\u26a0 ", .data$n_999, " valeur(s) = -999"),
                       ""),
          base::ifelse(.data$n_999 > 0 & .data$n_NA > 0,
                       "\n",
                       ""),
          base::ifelse(.data$n_NA > 0,
                       base::paste0("\u26a0 ", .data$n_NA, " valeur(s) NA"),
                       ""))
      )


    p <- p +
      ggplot2::geom_label(
        data = annots,
        ggplot2::aes(
          x = .data$x,
          y = .data$y,
          label = .data$label
        ),
        fill = "#FDECEC",
        colour = "red",
        inherit.aes = FALSE,
        hjust = 1.1,
        vjust = 1.1,
        size=3
      )
  }

  ope_sans_granulo <- data |>
    dplyr::group_by(.data$label_ope) |>
    dplyr::summarise(
      toutes_NA = base::all(base::is.na(.data$MGR_MESURES)),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$toutes_NA)

  if (nrow(ope_sans_granulo) > 0) {

    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Aucune valeur de granulom\u00e9trie pour : ",
        base::paste(ope_sans_granulo$label_ope, collapse = ", "),
        "</div>"
      )
    )
  }

  ggiraph::girafe(ggobj=p,
                  height_svg = 5)

}
