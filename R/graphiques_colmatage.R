#' Générer un graphique des mesures de colmatage par opération
#'
#' Cette fonction produit un graphique interactif permettant de visualiser les
#' mesures de colmatage selon la position latérale, le radier et l'opération
#' de mesure.
#'
#' Les valeurs manquantes (`NA`) sont représentées par une zone hachurée.
#' Les valeurs codées `-999`, correspondant à une absence de mesure,
#' sont représentées par un triangle rouge.
#'
#' Les graphiques sont organisés par opération et par radier grâce à un facettage.
#'
#' @param data Data frame contenant les données de colmatage.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{label_ope}{Libellé de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{MCO_RADIER}{Radier concerné par la mesure.}
#'   \item{MCO_POSITION_LATERALE}{Position latérale de la mesure.}
#'   \item{MCO_MESURE}{Valeur de colmatage mesurée.}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_colmatage_ope(data = donnees_colmatage)
#' }
#'
#' @keywords internal
#' @noRd
graph_colmatage_ope <- function(data) {

  data2 <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      label_ope = base::factor(
        .data$label_ope,
        levels = base::unique(.data$label_ope)))


  #--- Graphique
  p <- ggplot2::ggplot(data2) +

    #Points interactifs correspondant aux valeurs de DIP
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$MCO_POSITION_LATERALE,
        y = .data$MCO_MESURE,
        tooltip = base::paste0(
          "ope_date: ",
          .data$OPE_DATE_REALISATION,
          "<br>",
          "radier: ",
          .data$MCO_RADIER,
          "<br>",
          "position_laterale: ",
          .data$MCO_POSITION_LATERALE,
          "<br>",
          "valeur_colmatage: ",
          .data$MCO_MESURE,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>"),
        fill = .data$MCO_MESURE == -999,
        shape = .data$MCO_MESURE == -999,),
      size = 3
    )+
    ggplot2::scale_fill_manual(
      values = c(
        "TRUE" = "red",
        "FALSE" = "steelblue"),
      guide = "none")+
    ggplot2::scale_shape_manual(
      values = c(
        "TRUE" = 23,
        "FALSE" = 21),
      guide = "none"
    )+
    #utilisation de facet_grid pour avoir une facette par radier et par opération
    ggplot2::facet_grid(label_ope~MCO_RADIER)+

    #Mise en forme du graphique
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Mesures de colmatage par position lat\u00e9rale, radier et par op\u00e9ration ",
      x="Position lat\u00e9rale",
      y = "Valeur colmatage (cm)")+
    ggplot2::theme(axis.title = ggplot2::element_text(size=10, face="bold"),
                   axis.text= ggplot2::element_text(size=9),
                   plot.title = ggplot2::element_text(size = 12, face = "bold"),
                   legend.title = ggplot2::element_text(size = 10, face = "bold"),
                   strip.text = ggplot2::element_text(size = 8, face = "bold"),
                   legend.text = ggplot2::element_text(size=8),
                   legend.position = "right"
    )



  #mise en forme conditionnelle s'il manque des valeurs de colmatage
  if (base::any(base::is.na(data2$MCO_MESURE))){

    #identifier l'opération pour laquelle il manque la donnée
    mesure_na <- data2 |>
      dplyr::filter(base::is.na(.data$MCO_MESURE)) |>
      dplyr::mutate(
        pos = base::match(.data$MCO_POSITION_LATERALE,
                          base::levels(
                            base::factor(data2$MCO_POSITION_LATERALE))),
        xmin = .data$pos - 0.2,
        xmax = .data$pos + 0.2
      )|>
      dplyr::distinct(
        .data$OPE_ID,
        .data$code_pt_prelevement,
        .data$OPE_DATE_REALISATION,
        .data$label_ope,
        .data$MCO_RADIER,
        .data$MCO_POSITION_LATERALE,
        .data$xmin,
        .data$xmax)

    #si absence de valeur = -999, alors on fixe les limites de l'axe x avec les
    #min et max de nos valeurs de colmatage
    if(!base::any(data2$MCO_MESURE ==-999, na.rm=TRUE)){
      max_y <- base::max(data2$MCO_MESURE, na.rm = TRUE) +5
      min_y <- base::min(data2$MCO_MESURE, na.rm = TRUE) -5

      p<-p+
        ggplot2:: scale_y_continuous(limits = c(min_y, max_y))
    }

    #si présence de valeur = -999, alors on modifie les limites de l'axe des y
    if(base::any(data2$MCO_MESURE ==-999, na.rm=TRUE)){

      max_y <- base::max(data2$MCO_MESURE, na.rm = TRUE) +200

      p<-p+
        ggplot2::scale_y_continuous(limits = c(-1100, max_y))
    }

    p<- p+
      #ajouter un rectangle hachuré
      ggpattern::geom_rect_pattern(
        data = mesure_na,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = -Inf,
          ymax = Inf,
          pattern = "NA"
        ),
        inherit.aes = FALSE,
        pattern_fill = "lightcoral",
        pattern_colour = "lightcoral",
        pattern_alpha = 0.8,
        pattern_angle = 45,
        pattern_density = 0.4,
        fill = "white"
      )+
      ggpattern::scale_pattern_manual(
        values=c("NA" = "stripe")
      )+
      #ajout d'un rectangle interactif par dessus
      ggiraph::geom_rect_interactive(
        data = mesure_na,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = -Inf,
          ymax = Inf,
          tooltip = base::paste0(
            "ope_id: ",
            .data$OPE_ID,
            "<br>",
            "code_ppt: ",
            .data$code_pt_prelevement,
            "<br>",
            "ope_date: ",
            .data$OPE_DATE_REALISATION,
            "<br>")
        ),
        fill = NA,
        colour = NA)+
      ggplot2::labs(pattern = "")
  }


  ggiraph::girafe(
    ggobj = p,
    width_svg=8
  )
}
