#' Générer un graphique du nombre de transects par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' le nombre de transects réalisés lors des différentes opérations d'une
#' station.
#'
#' Le nombre de transects est évalué selon les seuils du protocole :
#' \itemize{
#'   \item moins de 13 transects : nombre insuffisant ;
#'   \item de 13 à 14 transects : nombre acceptable mais évaluation dégradée ;
#'   \item 15 transects ou plus : nombre conforme.
#' }
#'
#' Les opérations présentant des données manquantes sont signalées dans la
#' fiche HTML et matérialisées par une zone hachurée sur le graphique.
#'
#' Lorsque plusieurs points de prélèvement sont présents, un panneau distinct
#' est affiché pour chacun d'entre eux.
#'
#' @param data Data frame contenant les données de transects.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{Code_station_SANDRE}{Code de la station.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_ID_NUM}{Identifiant de l'opération au format numérique.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#'   \item{TRA_ID}{Identifiant du transect.}
#'   \item{TRA_NUM}{Numéro du transect.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_n_transect(data = donnees_transects)
#' }
#'
#' @keywords internal
#' @noRd
graph_n_transect<- function(data){

  data_filtre <- data |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_ID_NUM,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$TRA_ID,
      .data$TRA_NUM )|>
    dplyr::distinct() |>
    dplyr::group_by(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_ID_NUM,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE) |>
    dplyr::summarise(
      n_tra= dplyr::n_distinct(.data$TRA_ID),
      .groups = "drop") |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      ),
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement)),
      lib_n_tra = dplyr::case_when(
        .data$n_tra <13 ~ "Nombre de transects insuffisant",
        .data$n_tra <15 ~"Nombre de transects accept\u00e9 mais \u00e9valuation d\u00e9grad\u00e9e",
        TRUE ~"Nombre de transects OK"
      )
    )

  #objet contenant le nombr de points de prélèvement
  n_PP <- dplyr::n_distinct(data_filtre$code_pt_prelevement)
  max_y <- base::max(data_filtre$n_tra, na.rm = TRUE) +2

  #---Graphique
  p <- ggplot2::ggplot(data_filtre ) +

    #points interactifs correspondants aux nombres de transects
    ggiraph::geom_col_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$n_tra,
        fill =  .data$lib_n_tra ,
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
          "nombre de transects: ",
          .data$n_tra,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      color="black",
      width =0.4
    )+
    ggplot2::scale_fill_manual(
      values = c(
        "Nombre de transects OK" = "steelblue",
        "Nombre de transects accept\u00e9 mais \u00e9valuation d\u00e9grad\u00e9e" = "orange",
        "Nombre de transects insuffisant" = "red"))+

    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison du nombre de transects entre op\u00e9rations ",
      x="Date op\u00e9ration",
      y = "Nombre de transects",
      fill="L\u00e9gende")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size=8, face="bold"),
      axis.text= ggplot2::element_text(size=7),
      plot.title = ggplot2::element_text(size = 9, face = "bold"),
      legend.title = ggplot2::element_text(size = 8, face = "bold"),
      strip.text = ggplot2::element_text(size = 7, face = "bold"),
      legend.text = ggplot2::element_text(size=6.5)
    )


  #mise en forme conditionnelle s'il manque des valeurs de n_tra
  if (base::any(base::is.na(data_filtre$n_tra))){

    #identifier l'opération pour laquelle il manque la donnée
    ope_na <- data_filtre |>
      dplyr::filter(base::is.na(.data$n_tra)) |>
      dplyr::mutate(
        pos = base::match(
          .data$OPE_ID,
          levels(base::factor(data_filtre$OPE_ID))
        ),
        xmin = .data$pos - 0.2,
        xmax = .data$pos + 0.2
      )|>
      dplyr::distinct(.data$OPE_ID,
                      .data$code_pt_prelevement,
                      .data$OPE_DATE_REALISATION,
                      .data$xmin,
                      .data$xmax)

    #afficher un message pour prévenir et donner l'identifiant de l'opération
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur Nombre de transects manquante pour l\'op\u00e9ration : ",
        base::paste(ope_na$OPE_ID, collapse = ", "),
        "</div>"
      )
    )

    p<- p+
      #ajouter un rectangle hachuré
      ggpattern::geom_rect_pattern(
        data = ope_na,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = -Inf,
          ymax = Inf,
          pattern = "Donn\u00e9e manquante"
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
        values=c("Donn\u00e9e manquante" = "stripe") # hachures
      )+
      #ajout d'un rectangle interactif par dessus
      ggiraph::geom_rect_interactive(
        data = ope_na,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = -Inf,
          ymax = Inf,
          tooltip = paste0(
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
        colour = NA
      )+
      ggplot2::labs(pattern = "")
  }

  # si il y a plusieurs points de prélèvement,
  # afficher le graphique avec des facettes par point de prélèvement
  if (n_PP > 1) {
    p <- p +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$code_pt_prelevement),
        ncol = 1
      )
  }

  ggiraph::girafe(ggobj = p,
                  height_svg = 3.5)
}


#' Générer un graphique du nombre de points par transect et par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' le nombre de points relevés sur chaque transect entre les différentes
#' opérations réalisées sur une station.
#'
#' Pour chaque transect, le nombre de points observé est comparé au nombre
#' théorique attendu calculé à partir de la largeur plein bord du transect
#' et de la distance inter-points de l'opération.
#'
#' Les seuils minimum et maximum acceptables sont calculés à ±20 % du nombre
#' théorique attendu et représentés graphiquement.
#'
#' @param data Data frame contenant les données de transects et de points.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{Code_station_SANDRE}{Code de la station.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_ID_NUM}{identifiant de l'opération en version numérique.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#'   \item{label}{Libellé de l'opération utilisé pour le facettage.}
#'   \item{OPE_DIP}{Distance inter-points de l'opération.}
#'   \item{TRA_ID}{Identifiant du transect.}
#'   \item{TRA_NUM}{Identifiant du transect au format numérique.}
#'   \item{TRA_LPB}{Largeur plein bord du transect.}
#'   \item{POI_ID}{Identifiant du point de mesure.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_n_points_tra(data = donnees_points)
#' }
#'
#' @keywords internal
#' @noRd

graph_n_points_tra<- function(data){

  data_filtre <- data |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_ID_NUM,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$label,
      .data$OPE_DIP,
      .data$TRA_ID,
      .data$TRA_NUM,
      .data$TRA_LPB,
      .data$POI_ID)|>
    dplyr::distinct() |>
    dplyr::group_by(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_ID_NUM,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$label,
      .data$OPE_DIP,
      .data$TRA_ID,
      .data$TRA_NUM,
      .data$TRA_LPB) |>
    dplyr::summarise(
      n_points= dplyr::n_distinct(.data$POI_ID),
      .groups = "drop") |>
    dplyr::mutate(
      n_theorique = dplyr::if_else(
        .data$OPE_DIP > 0,
        base::round(.data$TRA_LPB / .data$OPE_DIP),
        NA_real_
      ),
      n_min= base::round(.data$n_theorique*0.8),
      n_max= base::round(.data$n_theorique*1.2),
      TRA_NUM= base::as.numeric(.data$TRA_NUM)) |>
    dplyr::arrange(.data$OPE_DATE_REALISATION, .data$TRA_NUM) |>
    dplyr::mutate(
      label = base::factor(
        .data$label,
        levels = base::unique(.data$label)))

  max_y <- base::max(data_filtre$n_points, na.rm = TRUE) +2

  #---Graphique
  p <- ggplot2::ggplot(data_filtre ) +

    #points interactifs correspondants aux nombres de transects
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$TRA_NUM,
        y = .data$n_points,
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
          "num\u00e9ro de transect: ",
          .data$TRA_NUM,
          "<br>",
          "nombre de points: ",
          .data$n_points,
          "<br>",
          "nombre th\u00e9orique: ",
          .data$n_theorique,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      shape=21,
      size =2.5,
      fill="steelblue"
    )+
    ggiraph::geom_point_interactive(
      ggplot2::aes(x=.data$TRA_NUM,
                   y=.data$n_max,
                   color=.data$n_max>=.data$n_points,
                   tooltip = base::paste0(
                     "num\u00e9ro de transect: ",
                     .data$TRA_NUM,
                     "<br>",
                     "nombre max de points attendu: ",
                     .data$n_max,
                     "<br>")),
      shape=6,
      size=1)+
    ggiraph::geom_point_interactive(
      ggplot2::aes(x=.data$TRA_NUM,
                   y=.data$n_min,
                   color=.data$n_min<=.data$n_points,
                   tooltip = base::paste0(
                     "num\u00e9ro de transect: ",
                     .data$TRA_NUM,
                     "<br>",
                     "nombre min de points attendu: ",
                     .data$n_min,
                     "<br>")),
      shape=2,
      size=1)+
    ggplot2::scale_color_manual(
      values = c(
        "TRUE" = "darkgreen",
        "FALSE" = "red"),
      guide = "none")+
    ggplot2::facet_wrap(
      ggplot2::vars(.data$label),
      ncol=2)+

    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::scale_x_continuous(
      breaks = seq(
        from = 1,
        to = base::max(data_filtre$TRA_NUM, na.rm = TRUE),
        by = 2))+
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison du nombre de points par transect entre op\u00e9rations ",
      x="Num\u00e9ro de transect",
      y = "Nombre de points")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size=8, face="bold"),
      axis.text= ggplot2::element_text(size=7),
      plot.title = ggplot2::element_text(size = 9, face = "bold"),
      legend.title = ggplot2::element_text(size = 8, face = "bold"),
      strip.text = ggplot2::element_text(size = 7, face = "bold"),
      legend.text = ggplot2::element_text(size=6.5)
    )


  ggiraph::girafe(ggobj = p,
                  height_svg = 5)
}

#' Générer un graphique des profondeurs des points par transect et par opération
#'
#' Cette fonction produit un graphique interactif permettant de visualiser
#' les profondeurs mesurées pour chaque point d'un transect et pour chaque
#' opération réalisée sur une station.
#'
#' La hauteur plein bord du transect est représentée par une ligne verte.
#'
#' Les points présentant une profondeur nulle sont mis en évidence en rouge,
#' car ils traduisent une anomalie vis-à-vis du protocole. Les points dont la
#' profondeur est égale à la hauteur plein bord sont également signalés dans
#' la légende.
#'
#' @param data Data frame contenant les données de points et de transects.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{label}{Libellé de l'opération utilisé pour le facettage.}
#'   \item{TRA_NUM}{Numéro du transect.}
#'   \item{TRA_HPB}{Hauteur plein bord du transect (m).}
#'   \item{POI_NUM}{Numéro du point.}
#'   \item{POI_PROFONDEUR}{Profondeur mesurée au point (cm).}
#'   \item{SUB_DEFINITION}{Description du substrat observé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_prof_point(data = donnees_points)
#' }
#'
#' @importFrom rlang .data
#' @keywords internal
#' @noRd


graph_prof_point<- function(data){

  data_filtre <- data |>
    dplyr::mutate(
      TRA_NUM= base::as.numeric(.data$TRA_NUM),
      TRA_HPB_cm = (.data$TRA_HPB) *100,
      TRA_HPB_cm_inv = (-.data$TRA_HPB_cm),
      TRA_HPB_cm_inv = base::ifelse(.data$TRA_HPB_cm_inv == -99900, NA, .data$TRA_HPB_cm_inv)) |>
    dplyr::arrange(.data$OPE_DATE_REALISATION,
                   .data$TRA_NUM) |>
    dplyr::mutate(
      label = base::factor(
        .data$label,
        levels = base::unique(.data$label)),
      #création d'une légende pour identifier si la profondeur du point 1 est égale à -HPB
      legende= dplyr::case_when(
        .data$POI_NUM=="1"& .data$POI_PROFONDEUR == 0 ~ "Profondeur 0",
        .data$POI_NUM=="1"& .data$POI_PROFONDEUR ==TRA_HPB_cm_inv ~"Profondeur = -HPB",
        TRUE~ "OK"))


  #--- Graphique
  p <- ggplot2::ggplot(data_filtre) +

    #ligne correspondant à la hauteur plein bord du transect
    ggiraph::geom_line_interactive(
      ggplot2::aes(
        x=.data$POI_NUM,
        y=.data$TRA_HPB_cm_inv,
        tooltip = base::paste0(
          "ope_id: ",
          .data$OPE_ID,
          "<br>",
          "code_ppt: ",
          .data$code_pt_prelevement,
          "<br>",
          "HPB_transect: ",
          .data$TRA_HPB_cm,
          " cm <br>")),
      color="darkgreen",
      linewidth=1.2)+

    #ligne en pointillets pour relier les points
    ggplot2::geom_line(
      ggplot2::aes(
        x = .data$POI_NUM,
        y = 0),
      color="blue",
      linetype="longdash")+

    ggplot2::geom_line(
      ggplot2::aes(
        x = .data$POI_NUM,
        y = .data$POI_PROFONDEUR),
      linetype="dashed")+

    #Points interactifs correspondant aux valeurs de DIP
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$POI_NUM,
        y = .data$POI_PROFONDEUR,
        fill = .data$legende,
        shape=.data$legende,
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
          "num_transect: ",
          .data$TRA_NUM,
          "<br>",
          "num_point: ",
          .data$ POI_NUM,
          "<br>",
          "profondeur: ",
          .data$POI_PROFONDEUR,
          " cm <br>",
          "Substrat: ",
          .data$SUB_DEFINITION,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")
      ),
      size = 2.5
    ) +
    ggplot2::scale_shape_manual(
      values = c(
        "Profondeur 0" = 21,
        "Profondeur = -HPB"=24,
        "OK" = 21
      )
    )+
    ggplot2::scale_fill_manual(
      values = c(
        "Profondeur 0" = "red",
        "Profondeur = -HPB"="orange",
        "OK" = "steelblue"
      )
    )+
    ggplot2::scale_x_continuous(
      breaks = seq(
        from = 1,
        to = base::max(data_filtre$POI_NUM, na.rm = TRUE),
        by = 2
      )
    )+
    ggplot2::scale_y_reverse(
      expand = ggplot2::expansion(add = 30))+

    ggplot2::facet_grid(TRA_NUM~label, scales="free")+


    #Mise en forme du graphique
    ggplot2::theme_bw() +


    ggplot2::labs(
      title = "Profondeur des points de chaque transect, par op\u00e9ration",
      x="Num\u00e9ro de point",
      y = "Profondeur du point (cm)",
      fill= "L\u00e9gende",
      shape="L\u00e9gende")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size=11, face="bold"),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size=11, face="bold"),
      strip.text = ggplot2::element_text(size = 8, face = "bold"),
      legend.position = "bottom")

  ggiraph::girafe(ggobj = p,
                  height_svg = 15)
}

#' Générer un graphique des largeurs plein bord et mouillées par transect
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les largeurs plein bord et les largeurs mouillées mesurées sur chaque
#' transect et pour chaque opération réalisée sur une station.
#'
#' Les transects présentant des valeurs incohérentes (largeur plein bord
#' inférieure à la largeur mouillée) sont automatiquement mis en évidence
#' par un encadrement rouge.
#'
#' Les transects présentant des valeurs manquantes sont signalés dans la
#' fiche HTML.
#'
#' @param data Data frame contenant les données de transects.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{label}{Libellé de l'opération utilisé pour le facettage.}
#'   \item{TRA_NUM}{Numéro du transect.}
#'   \item{TRA_LPB}{Largeur plein bord du transect (m).}
#'   \item{TRA_L_MOUILLEE}{Largeur mouillée du transect (m).}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_LPB_LM_tra(data = donnees_transects)
#' }
#'
#' @importFrom rlang .data
#' @keywords internal
#' @noRd

graph_LPB_LM_tra <- function(data){

  data_filtre<-data |>
    dplyr::select(
      -.data$POI_ID,
      -.data$POI_NUM,
      -.data$POI_PROFONDEUR) |>
    dplyr:: distinct() |>
    dplyr::mutate(
      TRA_NUM= base::as.numeric(.data$TRA_NUM)) |>
    dplyr::arrange(.data$OPE_DATE_REALISATION,
                   .data$TRA_NUM) |>
    dplyr::mutate(
      label = base::factor(
        .data$label,
        levels = base::unique(.data$label)))

  #définir la hauteur de l'axe y
  min_y <- base::min(data_filtre$TRA_LPB,
                     data_filtre$TRA_L_MOUILLEE,
                     na.rm = TRUE) - 3
  max_y <- base::max(data_filtre$TRA_LPB,
                     data_filtre$TRA_L_MOUILLEE,
                     na.rm = TRUE) + 2

  #---Vérification des dates et valeurs manquantes

  #identifier les opérations qui n'ont pas de valeur de largeur PB
  tra_sans_LPB<- data_filtre |>
    dplyr::filter(base::is.na(.data$TRA_LPB)) |>
    dplyr::distinct(.data$OPE_ID,
                    .data$TRA_NUM)

  #si présence d'opération sans largeur PB
  if (nrow(tra_sans_LPB) > 0) {
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur Largeur Plein Bord manquante pour : ",
        base::paste("Op\u00e9ration ",
                    tra_sans_LPB$OPE_ID,
                    " - Transect ",
                    tra_sans_LPB$TRA_NUM,
                    collapse = ", "),
        "</div>"
      )
    )
  }

  #identifier les opérations qui n'ont pas de valeur de largeur mouillée
  tra_sans_LM <- data_filtre |>
    dplyr::filter(base::is.na(.data$TRA_L_MOUILLEE)) |>
    dplyr::distinct(.data$OPE_ID,.data$TRA_NUM)

  #si présence d'opération sans largeur mouillée
  if (nrow(tra_sans_LM) > 0) {
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur Largeur mouill\u00e9e manquante pour : ",
        base::paste("Op\u00e9ration ",tra_sans_LM$OPE_ID, " - Transect ", tra_sans_LM$TRA_NUM, collapse = ", "),
        "</div>"
      )
    )
  }

  #---Graphique
  p <- ggplot2::ggplot(data_filtre) +

    #points interactifs correspondants aux largeurs plein bord
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$TRA_NUM,
        y = .data$TRA_LPB,
        fill = "Largeur Plein Bord",
        tooltip = paste0(
          "ope_id: ", .data$OPE_ID,
          "<br>code_ppt: ",.data$code_pt_prelevement,
          "<br>ope_date: ",.data$OPE_DATE_REALISATION,
          "<br>valeur_lpb: ", .data$TRA_LPB
        )
      ),
      size = 4,
      shape = 22
    ) +
    # Points interactifs correspondants aux largeurs mouillées
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$TRA_NUM,
        y = .data$TRA_L_MOUILLEE,
        fill = "Largeur Mouill\u00e9e",
        tooltip = paste0(
          "ope_id: ", .data$OPE_ID,
          "<br>code_ppt: ",.data$code_pt_prelevement,
          "<br>ope_date: ", .data$OPE_DATE_REALISATION,
          "<br>valeur_lm: ", .data$TRA_L_MOUILLEE
        )
      ),
      size = 4,
      shape = 21
    ) +

    #Définir les couleurs associées aux deux types de largeurs
    ggplot2::scale_fill_manual(
      values = c(
        "Largeur Plein Bord" = "#5773CCFF",
        "Largeur Mouill\u00e9e" = "#FFB900FF"
      )
    ) +
    ggplot2::facet_wrap(~label,
                        ncol=2)+

    #mise en forme du graphique
    ggplot2::scale_x_continuous(
      breaks = seq(
        from = 1,
        to =  base::max(data_filtre$TRA_NUM, na.rm = TRUE),
        by = 2
      )
    )+
    ggplot2::scale_y_continuous(limits = c(min_y, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des largeurs plein bord et largeurs mouill\u00e9es par
      transect et <br> par op\u00e9ration",
      x = "Num\u00e9ro de transect",
      y = "Largeur (m)",
      fill = "Type de largeur"
    ) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 11, face = "bold"),
      plot.title = ggtext::element_markdown(size = 12, face = "bold"),
      legend.title = ggplot2::element_text(size = 11, face = "bold"),
      legend.position = "bottom",
      legend.title.position = "top",
      strip.text = ggplot2::element_text(size = 8, face = "bold")
    )

  #Détecter les cas où largeur PB < Largeur mouillée et les faire ressortir graphiquement
  tra_incoherents <- data_filtre |>
    dplyr::filter(
      !is.na(.data$TRA_LPB),
      !is.na(.data$TRA_L_MOUILLEE),
      .data$TRA_LPB < .data$TRA_L_MOUILLEE) |>
    dplyr::mutate(
      xmin = .data$TRA_NUM - 0.5,
      xmax = .data$TRA_NUM + 0.5,
      ymin = .data$TRA_LPB - 2,
      ymax= .data$TRA_L_MOUILLEE + 3)

  #si il y a des largeurs plein bord < largeur mouillée, on encadre les points
  #concernés en rouge
  if (nrow(tra_incoherents) > 0) {

    p <- p +
      ggplot2::geom_rect(
        data = tra_incoherents,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = .data$ymin,
          ymax = .data$ymax
        ),
        inherit.aes = FALSE,
        fill = NA,
        alpha = 0.1,
        colour = "red",
        linewidth = 0.5
      )

  }
  #afficher le graphique interactif
  ggiraph::girafe(ggobj = p,
                  height_svg = 5.5)
}
