#' Générer un graphique de l'historique des opérations de prospection
#'
#' Cette fonction produit un graphique interactif représentant les dates des
#' opérations réalisées sur une station ainsi que les intervalles de temps
#' entre deux opérations consécutives.
#'
#' Les périodes entre opérations sont colorées selon leur conformité au
#' protocole de suivi :
#' \itemize{
#'   \item En avance protocole (< 4,6 ans)
#'   \item Conforme au protocole (entre 4,6 et 6,6 ans)
#'   \item En retard mais acceptable (entre 6,6 et 7,6 ans)
#'   \item En retard hors protocole (> 7,6 ans)
#' }
#'
#' En cas de date d'opération manquante, un message d'alerte est affiché
#' dans la fiche HTML.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' @param data Data frame contenant l'historique des opérations.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{Code_station_SANDRE}{Code de la station.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_historique_ope(data = donnees_operations)
#' }
#'
#' @keywords internal
#' @noRd

graph_historique_ope <- function(data) {

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)


  #Faire afficher un message si la date de réalisation est manquante
  #pour une opération
  if (base::any(base::is.na(data$OPE_DATE_REALISATION))) {

    ope_sans_date <- data |>
      dplyr::filter(base::is.na(.data$OPE_DATE_REALISATION)) |>
      dplyr::distinct(.data$OPE_ID)

    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Date manquante pour l\'op\u00e9ration : ",
        base::paste(ope_sans_date$OPE_ID, collapse = ", "),
        "</div>"
      )
    )
  }

  # calcul de la durée des périodes entre deux opérations consécutives
  # d'un même point de prélèvement

  periodes <- data |>
    dplyr::arrange(.data$code_pt_prelevement,
                   .data$OPE_DATE_REALISATION) |>
    dplyr::group_by(.data$code_pt_prelevement) |>
    dplyr::mutate(
      date_debut = .data$OPE_DATE_REALISATION,
      date_fin = dplyr::lead(.data$OPE_DATE_REALISATION) #renvoie la date de la ligne suivante
    ) |>
    dplyr::filter(!base::is.na(.data$date_fin)) |> #suppression de la dernière ligne (il n'y a pas d'opé suivante)
    dplyr::mutate(
      duree_ans = base::round(
        base::as.numeric(.data$date_fin - .data$date_debut) / 365.25, 1), #arrondir au dixième
      couleur = dplyr::case_when(
        .data$duree_ans <4.6 ~ "En avance protocole",
        .data$duree_ans <= 6.6 ~ "OK Protocole",
        .data$duree_ans <= 7.6 ~ "En retard, acceptable protocole",
        TRUE ~ "En retard, hors protocole"
      )
    )

  p <- ggplot2::ggplot(data) +

    #rectangles interactifs permettant de visualiser la durée
    #des périodes entre deux opérations
    ggiraph::geom_rect_interactive(
      data = periodes,
      ggplot2::aes(
        xmin = (.data$date_debut+30),
        xmax = (.data$date_fin-30),
        ymin = 0.8,
        ymax = 1.2,
        fill = .data$couleur,
        tooltip = base::paste0(
          .data$duree_ans, " ans entre les deux op\u00e9rations")),
      alpha = 0.4)+
    ggplot2::scale_fill_manual(
      values = c(
        "En avance protocole" = "grey",
        "OK Protocole" = "#7FC97F",
        "En retard, acceptable protocole" = "#FDB462",
        "En retard, hors protocole" = "#FB8072"),
      name = "Intervalle de temps entre op\u00e9rations")+
    #mise en forme de la légende associée
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        override.aes = base::list(
          colour = NA,
          linetype = 0)))+

    #points interactifs correspondant aux dates des opérations
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_DATE_REALISATION,
        y = .data$Code_station_SANDRE,
        shape = .data$code_pt_prelevement, #formes différentes par points de prélèvements
        tooltip = base::paste0(
          "ope_id: ",
          .data$OPE_ID,
          "<br>",
          "ope_date: ",
          .data$OPE_DATE_REALISATION
        ),
        data_id = .data$OPE_ID
      ),
      size = 3,
      stroke = 2,
      show.legend = TRUE
    ) +

    #mise en forme du graphique
    ggplot2::scale_shape_manual(values = c(1, 4, 15, 17, 18, 8)) +
    ggplot2::labs(
      y = NULL,
      x = "Date",
      title = "Historicit\u00e9 des jours de prospection, et mise en \u00e9vidence <br> de l\'intervalle de temps entre deux op\u00e9rations cons\u00e9cutives",
      shape = "Point de pr\u00e9l\u00e8vement"
    ) +
    ggplot2::theme_bw() +
    ggplot2::scale_x_date(
      date_breaks = "2 year",
      date_labels = "%Y-%m",
      expand = c(0.1, 0.1)
    ) +
    ggplot2::theme(
      axis.title= ggplot2::element_text(size = 8, face = "bold"),
      axis.text.x = ggplot2::element_text(size = 7, angle = 45, hjust = 1),
      plot.title = ggtext::element_markdown(size = 9, face = "bold"),
      axis.text.y = ggplot2::element_text(size = 7, face = "bold"),
      legend.text = ggplot2::element_text(size=6),
      legend.title= ggplot2::element_text(size=7, face="bold")
    )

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
                  height_svg = 4)
}


#' Générer un graphique des largeurs plein bord et mouillées par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les largeurs plein bord et les largeurs mouillées mesurées lors des
#' différentes opérations réalisées sur une station.
#'
#' Les opérations présentant des valeurs incohérentes (largeur plein bord
#' inférieure à la largeur mouillée) sont automatiquement mises en évidence
#' par un encadrement rouge.
#'
#' Les opérations pour lesquelles une largeur plein bord ou une largeur
#' mouillée est absente sont signalées dans la fiche HTML.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' @param data Data frame contenant les mesures de largeur.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_LPBEV}{Largeur plein bord (m).}
#'   \item{OPE_LMEV}{Largeur mouillée (m).}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_LPB_LM_ope(data = donnees_largeur)
#' }
#'
#' @keywords internal
#' @noRd


graph_LPB_LM_ope <- function (data){

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)

  #définir la hauteur de l'axe y
  max_y <- base::max(data$OPE_LPBEV, data$OPE_LMEV, na.rm = TRUE) +03

  #---Vérification des dates et valeurs manquantes

  #identifier les opérations qui n'ont pas de valeur de largeur PB
  ope_sans_LPBEV <- data |>
    dplyr::filter(base::is.na(.data$OPE_LPBEV)) |>
    dplyr::distinct(.data$OPE_ID)

  #si présence d'opération sans largeur PB
  if (nrow(ope_sans_LPBEV) > 0) {
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur Largeur Plein Bord manquante pour l\'op\u00e9ration : ",
        base::paste(ope_sans_LPBEV$OPE_ID, collapse = ", "),
        "</div>"
      )
    )
  }

  #identifier les opérations qui n'ont pas de valeur de largeur mouillée
  ope_sans_LMEV <- data |>
    dplyr::filter(base::is.na(.data$OPE_LMEV)) |>
    dplyr::distinct(.data$OPE_ID)

  #si présence d'opération sans largeur mouillée
  if (nrow(ope_sans_LMEV) > 0) {
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur Largeur mouill\u00e9e manquante pour l\'op\u00e9ration : ",
        base::paste(ope_sans_LMEV$OPE_ID, collapse = ", "),
        "</div>"
      )
    )
  }

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      )
    )

  #---Graphique
  p <- ggplot2::ggplot(data) +

    #points interactifs correspondants aux largeurs plein bord
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_LPBEV,
        fill = "Largeur Plein Bord",
        tooltip = base::paste0(
          "ope_id: ", .data$OPE_ID,
          "<br>code_ppt: ", .data$code_pt_prelevement,
          "<br>ope_date: ", .data$OPE_DATE_REALISATION,
          "<br>valeur_lpb: ", .data$OPE_LPBEV,
          "<br>protocole: ", .data$OPE_VERSION_PROTOCOLE_LIBELLE
        )
      ),
      size = 4,
      shape = 22
    ) +
    # Points interactifs correspondants aux largeurs mouillées
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_LMEV,
        fill = "Largeur Mouill\u00e9e",
        tooltip = base::paste0(
          "ope_id: ", .data$OPE_ID,
          "<br>code_ppt: ", .data$code_pt_prelevement,
          "<br>ope_date: ", .data$OPE_DATE_REALISATION,
          "<br>valeur_lm: ", .data$OPE_LMEV,
          "<br>protocole: ", .data$OPE_VERSION_PROTOCOLE_LIBELLE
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

    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des largeurs plein bord et largeurs mouill\u00e9es par op\u00e9ration",
      x = "Num\u00e9ro d\'op\u00e9ration",
      y = "Largeur (m)",
      fill = "Type de largeur"
    ) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 8, face = "bold"),
      plot.title = ggplot2::element_text(size = 10, face = "bold"),
      legend.title = ggplot2::element_text(size = 8, face = "bold"),
      axis.text= ggplot2::element_text(size=7),
      strip.text = ggplot2::element_text(size = 7, face = "bold"),
      legend.text = ggplot2::element_text(size=6.5)
    )

  #Détecter les cas où largeur PB < Largeur mouillée et les faire ressortir graphiquement
  ope_incoherents <- data |>
    dplyr::filter(
      !base::is.na(.data$OPE_LPBEV),
      !base::is.na(.data$OPE_LMEV),
      .data$OPE_LPBEV < .data$OPE_LMEV) |>
    dplyr::mutate(
      xmin = base::as.numeric(.data$OPE_ID) - 1,
      xmax = base::as.numeric(.data$OPE_ID) + 1,
      ymin = .data$OPE_LPBEV - 2,
      ymax= .data$OPE_LMEV + 3)

  #si il y a des largeurs plein bord < largeur mouillée, on encadre les points
  #concernés en rouge
  if (nrow(ope_incoherents) > 0) {

    p <- p +
      ggplot2::geom_rect(
        data = ope_incoherents,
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

  # si il y a plusieurs points de prélèvement,
  # afficher le graphique avec des facettes par point de prélèvement
  if (n_PP > 1) {
    p <- p +
      ggplot2::facet_wrap(ggplot2::vars(.data$code_pt_prelevement),
                          ncol = 1)
  }

  ggiraph::girafe(ggobj = p,
                  height_svg = 3.5)
}

#' Générer un graphique des longueurs de station par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les longueurs de station mesurées lors des différentes opérations
#' réalisées sur une station.
#'
#' Les valeurs manquantes sont représentées par une zone hachurée couvrant
#' l'ensemble du panneau correspondant à l'opération concernée.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' Les opérations pour lesquelles aucune longueur de station n'est renseignée
#' sont signalées dans la fiche HTML.
#'
#' @param data Data frame contenant les données de longueur de station.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_LR}{Longueur de station mesurée (m).}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_LR_ope(data = donnees_longueur)
#' }
#'
#' @keywords internal
#' @noRd


graph_LR_ope <- function(data) {

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)

  #objet contenant la hauteur de l'axe y
  max_y <- base::max(data$OPE_LR, na.rm = TRUE)+20

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      )
    )

  #---Graphique
  p <- ggplot2::ggplot(data ) +

    #points interactifs correspondants aux longueurs de station
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_LR,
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
          "valeur_LR: ",
          .data$OPE_LR,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      size = 6,
      shape = 21,
      fill="steelblue"
    )+


    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des longueurs de station entre op\u00e9rations ",
      x="Num\u00e9ro d\'op\u00e9ration",
      y = "Longueur (m)")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size=16, face="bold"),
      axis.text= ggplot2::element_text(size=14),
      plot.title = ggplot2::element_text(size = 16, face = "bold"),
      legend.title = ggplot2::element_text(size = 15, face = "bold"),
      strip.text = ggplot2::element_text(size = 14, face = "bold"),
      legend.text = ggplot2::element_text(size=14),
      legend.position = "bottom"
    )


  # #mise en forme conditionnelle s'il manque des valeurs de longueur
  if (base::any(base::is.na(data$OPE_LR))){

    #identifier l'opération pour laquelle il manque la donnée
    ope_na <- data |>
      dplyr::filter(base::is.na(.data$OPE_LR)) |>
      dplyr::mutate(
        pos = base::match(
          .data$OPE_ID,
          levels(base::factor(data$OPE_ID))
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
        "\u26a0 Valeur Longueur manquante pour l\'op\u00e9ration : ",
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
                  height_svg = 5)
}


#' Générer un graphique des distances inter-points par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les distances inter-points mesurées lors des différentes opérations
#' réalisées sur une station.
#'
#' Les valeurs manquantes sont représentées par une zone hachurée couvrant
#' l'ensemble du panneau correspondant à l'opération concernée.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' @param data Data frame contenant les données de distance inter-point.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_DIP}{Distance inter-point mesurée (m).}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_DIP_ope(data = donnees_DIP)
#' }
#'
#' @keywords internal
#' @noRd

graph_DIP_ope <- function(data) {

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)

  #limites supérieures et inférieures de l'axe y
  limit_sup_y <- base::max(data$OPE_DIP, na.rm = TRUE) +0.2
  limit_inf_y <- base::min(data$OPE_DIP, na.rm = TRUE) -0.2

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      )
    )

  #--- Graphique
  p <- ggplot2::ggplot(data) +

    #Points interactifs correspondant aux valeurs de DIP
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_DIP,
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
          "valeur_DIP: ",
          .data$OPE_DIP,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      size = 6,
      shape = 21,
      fill="steelblue"
    )+

    #Mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(limit_inf_y,
                                           limit_sup_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des distances inter-points entre op\u00e9rations ",
      x="Num\u00e9ro d\'op\u00e9ration",
      y = "Distance inter-point (m)")+
    ggplot2::theme(axis.title = ggplot2::element_text(size=16, face="bold"),
                   axis.text= ggplot2::element_text(size=14),
                   plot.title = ggplot2::element_text(size = 16, face = "bold"),
                   legend.title = ggplot2::element_text(size = 15, face = "bold"),
                   strip.text = ggplot2::element_text(size = 14, face = "bold"),
                   legend.text = ggplot2::element_text(size=14),
                   legend.position = "bottom"
    )

  #mise en forme conditionnelle s'il manque des valeurs de DIP
  if (base::any(base::is.na(data$OPE_DIP))){

    #identifier l'opération pour laquelle il manque la donnée
    ope_na <- data |>
      dplyr::filter(base::is.na(.data$OPE_DIP)) |>
      dplyr::mutate(
        pos = base::match(
          .data$OPE_ID,
          levels(base::factor(data$OPE_ID))
        ),
        xmin = .data$pos - 0.2,
        xmax = .data$pos + 0.2
      )|>
      dplyr::distinct(.data$OPE_ID,
                      .data$code_pt_prelevement,
                      .data$OPE_DATE_REALISATION,
                      .data$xmin,
                      .data$xmax)

    #afficher un message
    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>",
        "\u26a0 Valeur DIP manquante pour l\'op\u00e9ration : ",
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
      ggpattern:: scale_pattern_manual(
        values=c("Donn\u00e9e manquante" = "stripe")
      )+
      #ajout d'un rectangle interactif par dessus
      ggiraph::geom_rect_interactive(
        data = ope_na,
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
                  height_svg = 5)
}


#' Générer un graphique des pentes de ligne d'eau par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les pentes de ligne d'eau mesurées lors des différentes opérations
#' réalisées sur une station.
#'
#' Les opérations présentant une valeur manquante sont signalées dans la
#' fiche HTML et représentées par une zone hachurée sur le graphique.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' @param data Data frame contenant les données de pente de ligne d'eau.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_PENTE_LIGNE_EAU}{Pente de ligne d'eau (‰).}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole utilisé.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_pente_ope(data = donnees_pente)
#' }
#'
#' @keywords internal
#' @noRd

graph_pente_ope<- function(data) {

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)

  #objet contenant la hauteur de l'axe y
  max_y <- base::max(data$OPE_PENTE_LIGNE_EAU, na.rm = TRUE)+2

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      )
    )

  #---Graphique
  p <- ggplot2::ggplot(data ) +

    #points interactifs correspondants aux valeurs de pente
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_PENTE_LIGNE_EAU,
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
          "valeur_pente: ",
          .data$OPE_PENTE_LIGNE_EAU,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      size = 6,
      shape = 21,
      fill="steelblue"
    )+


    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des pentes de ligne d\'eau mesur\u00e9es entre <br> op\u00e9rations ",
      x="Num\u00e9ro d\'op\u00e9ration",
      y = "Pente (\u2030)")+
    ggplot2::theme(
      axis.title = ggplot2::element_text(size=16, face="bold"),
      axis.text= ggplot2::element_text(size=14),
      plot.title = ggtext::element_markdown(size = 16, face = "bold"),
      legend.title = ggplot2::element_text(size = 15, face = "bold"),
      strip.text = ggplot2::element_text(size = 14, face = "bold"),
      legend.text = ggplot2::element_text(size=14),
      legend.position = "bottom"
    )


  # #mise en forme conditionnelle s'il manque des valeurs de pente
  if (base::any(base::is.na(data$OPE_PENTE_LIGNE_EAU))){

    #identifier l'opération pour laquelle il manque la donnée
    ope_na <- data |>
      dplyr::filter(base::is.na(.data$OPE_PENTE_LIGNE_EAU)) |>
      dplyr::mutate(
        pos = base::match(
          .data$OPE_ID,
          levels(base::factor(data$OPE_ID))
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
        "\u26a0 Valeur de pente manquante pour l\'op\u00e9ration : ",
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
                  height_svg = 5)
}



#' Générer un graphique du débit mesuré par opération
#'
#' Cette fonction produit un graphique interactif permettant de comparer
#' les débits mesurés lors des différentes opérations réalisées sur une
#' station.
#'
#' Les valeurs manquantes sont représentées par une zone hachurée couvrant
#' l'ensemble du panneau correspondant à l'opération concernée.
#'
#' Lorsque plusieurs points de prélèvement sont présents, le graphique est
#' facetté afin d'afficher un panneau distinct pour chaque point.
#'
#' @param data Data frame contenant les données de débit.
#' Les colonnes suivantes sont requises :
#' \describe{
#'   \item{OPE_ID}{Identifiant de l'opération.}
#'   \item{OPE_DATE_REALISATION}{Date de réalisation de l'opération.}
#'   \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   \item{OPE_DEBIT_MESURE}{Débit mesuré (m³/s).}
#'   \item{OPE_VERSION_PROTOCOLE_LIBELLE}{Libellé du protocole de mesure.}
#' }
#'
#' @return Un objet interactif de classe `girafe`.
#'
#' @examples
#' \dontrun{
#' graph_debit_ope(data = donnees_debit)
#' }
#'
#' @keywords internal
#' @noRd

graph_debit_ope<- function(data) {

  #objet contenant le nombre de points de prélèvement
  n_PP <- dplyr::n_distinct(data$code_pt_prelevement)

  #objet contenant la hauteur de l'axe y
  max_y <- base::max(data$OPE_DEBIT_MESURE, na.rm = TRUE)+2

  data <- data |>
    dplyr::arrange(.data$OPE_DATE_REALISATION) |>
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)
      )
    )

  #---Graphique
  p <- ggplot2::ggplot(data ) +

    #points interactifs correspondants au débit de la station
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        x = .data$OPE_ID,
        y = .data$OPE_DEBIT_MESURE,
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
          "valeur_debit: ",
          .data$OPE_DEBIT_MESURE,
          "<br>",
          "protocole: ",
          .data$OPE_VERSION_PROTOCOLE_LIBELLE,
          "<br>")),
      size = 6,
      shape = 21,
      fill="steelblue"
    )+


    #mise en forme du graphique
    ggplot2::scale_y_continuous(limits = c(0, max_y)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      title = "Comparaison des d\u00e9bits mesur\u00e9s entre op\u00e9rations ",
      x="Num\u00e9ro d\'op\u00e9ration",
      y = "D\u00e9bit (m3/s)")+
    ggplot2::theme(axis.title = ggplot2::element_text(size=16, face="bold"),
                   axis.text= ggplot2::element_text(size=14),
                   plot.title = ggplot2::element_text(size = 16, face = "bold"),
                   legend.title = ggplot2::element_text(size = 15, face = "bold"),
                   strip.text = ggplot2::element_text(size = 14, face = "bold"),
                   legend.text = ggplot2::element_text(size=14),
                   legend.position = "bottom"
    )


  # #mise en forme conditionnelle s'il manque des valeurs de débit
  if (base::any(base::is.na(data$OPE_DEBIT_MESURE))){

    #identifier l'opération pour laquelle il manque la donnée
    ope_na <- data |>
      dplyr::filter(base::is.na(.data$OPE_DEBIT_MESURE)) |>
      dplyr::arrange(.data$OPE_DATE_REALISATION) |>
      dplyr::mutate(
        pos = base::match(
          .data$OPE_ID,
          levels(base::factor(data$OPE_ID))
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
        "\u26a0 Valeur d\u00e9bit manquante pour l\'op\u00e9ration : ",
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
                  height_svg = 5)
}
