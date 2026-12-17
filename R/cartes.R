#' Générer la carte de localisation d'une station de suivi
#'
#' Cette fonction génère une carte interactive affichant la localisation
#' des points de prélèvement associés à une station. La carte utilise un fond
#' OpenStreetMap, affiche les points de prélèvement sous forme interactive
#' (info-bulles au survol) et ajoute automatiquement une flèche du nord ainsi
#' qu'une échelle graphique.
#'
#' Utilisée dans la partie 1 de la fiche station.
#'
#' @param data Objet spatial de classe `sf` contenant les points de prélèvement.
#'   Les colonnes suivantes doivent être présentes :
#'   \describe{
#'     \item{Code_station_SANDRE}{Code de la station.}
#'     \item{code_pt_prelevement}{Code du point de prélèvement.}
#'   }
#'
#' @return Un objet interactif de classe `girafe` pouvant être affiché
#' dans une application Shiny, un document Quarto/R Markdown ou un navigateur.
#'
#' @examples
#' \dontrun{
#' carte_station(data = station_sf)
#' }
#'
#' @keywords internal
#' @noRd

carte_station <- function(data){

  bbox <- sf::st_bbox(data)

  map_station <- ggplot2::ggplot() +

    #fond de carte open street map
    ggspatial::annotation_map_tile(type = "osm",
                                   progress="none") +

    #Points interactifs correspondant à la localisation des points de prélèvement
    ggiraph::geom_sf_interactive(
      data = data,
      ggplot2::aes(
        shape=.data$code_pt_prelevement,
        tooltip = base::paste(
          "Station :", .data$Code_station_SANDRE,
          "\nPoint de pr\u00e9l\u00e8vement :", .data$code_pt_prelevement
        )
      ),
      colour = "darkgreen",
      size = 5.5
    ) +

    #emprise de la carte
    ggplot2::coord_sf(
      xlim = c(bbox["xmin"] - 300, bbox["xmax"] + 300),
      ylim = c(bbox["ymin"] - 300, bbox["ymax"] + 300)) +

    #Mise en forme générale
    ggplot2::labs(
      title="Visualisation de la position g\u00e9ographique des points de pr\u00e9l\u00e8vement",
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title=ggtext::element_markdown(size=15, face="bold"),
      legend.title = ggplot2::element_text(size=13, face="bold"),
      legend.text= ggplot2::element_text(size=11),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank()
    ) +

    #ajouter le nord
    ggspatial::annotation_north_arrow(
      which_north = "true",
      style = ggspatial::north_arrow_orienteering(),
      width = grid::unit(0.5, "cm"),
      height = grid::unit(0.6, "cm")
    )+

    #ajouter l'échelle
    ggspatial::annotation_scale(
      location = "br",
      line_width = 0.50,
      height = grid::unit(0.3, "cm")
    )

  #afficher la carte interactive
  carte <- ggiraph::girafe(
    ggobj = map_station)

  return(carte)
}
