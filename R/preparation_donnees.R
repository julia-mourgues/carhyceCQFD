#' Préparer les données de description de station
#'
#' Fonction interne utilisée pour préparer les informations générales
#' d'une station à partir des données CARHYCE.
#'
#' @param data Table contenant les données CARHYCE.
#' @param id_station Code SANDRE de la station.
#'
#' @return Un data.frame.
#'
#' @keywords internal
#' @noRd
#'
prepare_data_sta <- function(data, id_station){

  #Sélection et arrangement des données
  info_station <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$SME_LB_STATION_MESURE_EAUX_SURFACE,
      .data$SME_CD_DEPARTEMENT,
      .data$Libelle_departement,
      .data$Region,
      .data$Libelle_bassin,
      .data$SME_COORD_X_STATION_MESURE_EAUX_SURFACE,
      .data$SME_COORD_Y_STATION_MESURE_EAUX_SURFACE,
      .data$TPR_LIBELLE,
      .data$OPE_CODE,
      .data$code_pt_prelevement,
      .data$OPE_DATE_REALISATION) |>
    dplyr::distinct() |> #enlever les doublons
    dplyr::mutate(OPE_DATE_REALISATION =
                    base::as.Date(.data$OPE_DATE_REALISATION,
                                  format = "%d/%m/%Y"))|>
    dplyr::group_by(
      .data$Code_station_SANDRE,
      .data$SME_LB_STATION_MESURE_EAUX_SURFACE,
      .data$SME_CD_DEPARTEMENT,
      .data$Libelle_departement,
      .data$Region,
      .data$Libelle_bassin,
      .data$SME_COORD_X_STATION_MESURE_EAUX_SURFACE,
      .data$SME_COORD_Y_STATION_MESURE_EAUX_SURFACE,
      .data$TPR_LIBELLE) |>
    dplyr::summarise(
      nombre_operation = dplyr::n_distinct(.data$OPE_CODE), #compter le nombre d'opération par station
      nombre_pt_prelevement = dplyr::n_distinct(.data$code_pt_prelevement), #compter le nombre de points de prélèvement différents
      code_pt_prelevement = base::list(base::unique(.data$code_pt_prelevement)), #lister les différents codes de points de prélèvements
      date_premiere_ope = base::min(.data$OPE_DATE_REALISATION, na.rm = TRUE), #récupérer la date de la première opération
      date_derniere_ope = base::max(.data$OPE_DATE_REALISATION, na.rm = TRUE), #récupérer la date de la dernière opération
      .groups = "drop"
    ) |>
    dplyr::rename(
      libelle_station = .data$SME_LB_STATION_MESURE_EAUX_SURFACE,
      code_departement= .data$SME_CD_DEPARTEMENT,
      coord_x = .data$SME_COORD_X_STATION_MESURE_EAUX_SURFACE,
      coord_y = .data$SME_COORD_Y_STATION_MESURE_EAUX_SURFACE,
      systeme_projection = .data$TPR_LIBELLE)

  info_station
}

#' Fonction permettant de préparer les données pour la partie "historicité de prospection"
#' @keywords internal
#' @noRd
#'
prepare_data_jour_ope <- function(data, id_station){

  jour_ope <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$OPE_DATE_REALISATION,
      .data$RME_NOM,
      .data$VAL_LIBELLE,
      .data$QUA_LIBELLE) |>
    dplyr::distinct() |>
    dplyr::arrange(.data$OPE_ID) |>
    dplyr::mutate(OPE_DATE_REALISATION =
                    base::as.Date(.data$OPE_DATE_REALISATION,
                                  format = "%d/%m/%Y")) |>
    #convertir les variables en facteurs ordonnés pour faciliter l'affichage dans les graphiques
    dplyr::mutate(
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement))
    )
  jour_ope
}

#' Fonction permettant de préparer les données pour la partie
#' "Mesures générales par opération"
#' @keywords internal
#' @noRd

prepare_mesures_ope <- function(data, id_station){

  table_mesures <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$OPE_DEBIT_MESURE,
      .data$OPE_DEBIT_STATION_HYDRO,
      .data$OPE_LPBEV,
      .data$OPE_LMEV,
      .data$OPE_LR,
      .data$OPE_DIP,
      .data$OPE_PENTE_LIGNE_EAU) |>
    dplyr::distinct() |>
    dplyr::mutate(
      OPE_DATE_REALISATION =
        base::as.Date(.data$OPE_DATE_REALISATION, format = "%d/%m/%Y"),
      OPE_ID_NUM = base::as.numeric(.data$OPE_ID)) |>
    dplyr::arrange(.data$OPE_ID_NUM)|>
    #convertir les variables en facteurs ordonnés pour faciliter l'affichage dans les graphiques
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)),
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement))
    )

  table_mesures
}

#' Fonction permettant de préparer les données pour la partie
#' "Transects"
#' @keywords internal
#' @noRd
prepare_table_transects <- function(data,
                                    id_station){

  data_filtre <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$OPE_DIP,
      .data$TRA_ID,
      .data$TRA_NUM,
      .data$TRA_REMARQUES,
      .data$TRA_LPB,
      .data$TRA_L_MOUILLEE,
      .data$TRA_HPB,
      .data$POI_ID,
      .data$POI_NUM,
      .data$POI_PROFONDEUR,
      .data$SUB_CODE,
      .data$SUB_DEFINITION)|>
    dplyr::distinct() |>
    dplyr::mutate(
      OPE_DATE_REALISATION =
        base::as.Date(.data$OPE_DATE_REALISATION, format = "%d/%m/%Y"),
      OPE_ID_NUM= base::as.numeric(.data$OPE_ID),  #créer une version numérique de la variable OPE_ID
      label = base::paste0("OPE_ID: ", #les labels permettrons de renommer les facettes des graphiques
                           .data$OPE_ID)) |>
    dplyr::arrange(.data$OPE_ID_NUM)|>  #mettre dans l'ordre croissant de num\u00e9ro d'opération
    #convertir les variables en facteurs ordonnés pour faciliter l'affichage dans les graphiques
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)),
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement))
    )

  data_filtre
}

#' Granulométrie"
#' @keywords internal
#' @noRd
prepare_table_granulo<-function(data, id_station){

  etude_granulo <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE ==  id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$OPE_ID,
      .data$OPE_CODE,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$OPE_DATE_REALISATION,
      .data$code_pt_prelevement,
      .data$MGR_ID,
      .data$MGR_MESURES
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      OPE_DATE_REALISATION = base::as.Date(
        .data$OPE_DATE_REALISATION,
        format = "%d/%m/%Y"),
      OPE_ID_NUM= base::as.numeric(.data$OPE_ID),  #créer une version numérique de la variable OPE_ID
      label_ope = base::paste0("OPE_ID: ", #les labels permettrons de renommer les facettes des graphiques
                               .data$OPE_ID, " ; code_pp: ",
                               .data$code_pt_prelevement),
      MGR_MESURES=base::as.numeric(.data$MGR_MESURES)) |>
    dplyr::arrange(.data$OPE_ID_NUM)|>  #mettre dans l'ordre croissant de num\u00e9ro d'opération
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)),
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement)),
      label_ope = base::factor(
        .data$label_ope,
        levels = base::unique(.data$label_ope))
    )
  etude_granulo
}

#' @keywords internal
#' @noRd
prepare_table_colmatage <- function(data, id_station){

  table_colmatage <- data |>
    dplyr::filter(.data$Code_station_SANDRE ==  id_station) |>
    dplyr::select(.data$Code_station_SANDRE,
                  .data$OPE_ID,
                  .data$OPE_CODE,
                  .data$OPE_VERSION_PROTOCOLE_LIBELLE,
                  .data$OPE_DATE_REALISATION,
                  .data$code_pt_prelevement,
                  .data$MCO_ID,
                  .data$MCO_RADIER,
                  .data$MCO_POSITION_LATERALE,
                  .data$MCO_MESURE) |>
    dplyr::distinct() |>
    dplyr::mutate(OPE_DATE_REALISATION =base::as.Date(.data$OPE_DATE_REALISATION,
                                                      format = "%d/%m/%Y"),
                  OPE_ID_NUM= base::as.numeric(.data$OPE_ID),  #créer une version numérique de la variable OPE_ID
                  label_ope = base::paste0("OPE: ", .data$OPE_ID),
                  MCO_MESURE= base::as.numeric(.data$MCO_MESURE)) |>
    dplyr::arrange(.data$OPE_ID_NUM)|>  #mettre dans l'ordre croissant de num\u00e9ro d'opération
    dplyr::mutate(
      OPE_ID = base::factor(
        .data$OPE_ID,
        levels = base::unique(.data$OPE_ID)),
      code_pt_prelevement = base::factor(
        .data$code_pt_prelevement,
        levels = base::unique(.data$code_pt_prelevement)),
      label_ope = base::factor(
        .data$label_ope,
        levels = base::unique(.data$label_ope)),
      MCO_POSITION_LATERALE = base::factor(
        .data$MCO_POSITION_LATERALE,
        levels = base::unique(.data$MCO_POSITION_LATERALE))
    )
  table_colmatage
}

#' Préparer les coordonnées des points de prélèvement
#'
#' Fonction interne permettant de préparer les coordonnées des points de
#' prélèvement d'une station et de les convertir en objet spatial `sf`.
#'
#' Les coordonnées initialement exprimées en Lambert-93 (EPSG:2154) sont
#' reprojetées en Web Mercator (EPSG:3857) afin de permettre leur affichage
#' sur un fond cartographique OpenStreetMap.
#'
#' @param data Table contenant les données CARHYCE.
#' @param id_station Code SANDRE de la station.
#'
#' @return Un objet de classe `sf`.
#'
#' @keywords internal
#' @noRd

table_coord_ppt <- function(data,
                            id_station) {

  coord_ppt <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$SME_LB_STATION_MESURE_EAUX_SURFACE,
      .data$SME_CD_DEPARTEMENT,
      .data$Libelle_departement,
      .data$Region,
      .data$code_pt_prelevement,
      .data$PPR_COORD_X_AVAL_POINT_EAUX_SURF,
      .data$PPR_COORD_Y_AVAL_POINT_EAUX_SURF) |>
    dplyr::distinct() |>
    dplyr::mutate(
      PPR_COORD_X_AVAL_POINT_EAUX_SURF=
        base::as.numeric(.data$PPR_COORD_X_AVAL_POINT_EAUX_SURF),
      PPR_COORD_Y_AVAL_POINT_EAUX_SURF=
        base::as.numeric(.data$PPR_COORD_Y_AVAL_POINT_EAUX_SURF)) |>

    #Passage au format sf, pour avoir des données spatiales
    sf::st_as_sf(coords = c("PPR_COORD_X_AVAL_POINT_EAUX_SURF",
                            "PPR_COORD_Y_AVAL_POINT_EAUX_SURF"),
                 crs=2154) |> #les données initiales sont en Lambert83 (EPSG:2154)

    sf::st_transform(3857) #reprojeter les données en Web mercator,
  #car on utilise Open street map en fond de carte

  coord_ppt
}
