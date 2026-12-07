#' Mettre en forme les informations générales d'une station
#'
#' Fonction interne permettant de transformer les informations descriptives
#' d'une station en tableau formaté avec le package `gt`.
#'
#' Lorsque plusieurs points de prélèvement sont associés à la station,
#' un message d'alerte est affiché dans la fiche HTML.
#'
#' @param data Table produite par `prepare_data_sta()`.
#'
#' @return Un objet de classe `gt_tbl`.
#'
#' @keywords internal
#' @noRd
table_info_station <- function(data){


  #afficher un message SI il y a plusieurs points de prélèvement pour la station
  if (data$nombre_pt_prelevement > 1) {

    base::cat(
      base::paste0(
        "<div class=\'alerte-rouge\'>", #mise en forme définie dans le css
        "\u26a0 Plusieurs points de pr\u00e9l\u00e8vement !", #message à afficher
        "</div>"
      )
    )
  }

  # Passage au format long
  info_station_long <- data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::everything(),
        base::as.character)) |>
    tidyr::pivot_longer(
      cols = dplyr::everything(),
      names_to = "variable",
      values_to = "valeur") |>

    #mise en forme du tableau avec gt()
    gt::gt() |>
    gt::tab_options(
      column_labels.hidden = TRUE,     # cacher les noms de colonnes
      table.font.size = 13,            # taille de police
      table.border.top.color = "black",
      table.border.bottom.color = "black",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2)
    ) |>
    gt::cols_align(align = "left") |> #aligner le texte sur la gauche
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(columns = 1)   # première colonne en gras
    )
  #retourner le tableau
  info_station_long

}


#' Générer un tableau récapitulatif des opérations
#'
#' Fonction interne permettant de produire un tableau récapitulatif des
#' opérations réalisées sur une station.
#'
#' Le tableau présente notamment les informations relatives à la date
#' d'opération, au protocole utilisé, au réseau de suivi ainsi qu'aux
#' statuts d'avancement, de validation et de qualification.
#'
#' @param data Table contenant les données CARHYCE.
#' @param id_station Code SANDRE de la station.
#'
#' @return Un objet de classe `gt_tbl`.
#'
#' @keywords internal
#' @noRd
table_info_ope <- function(data, id_station){

  #arrangement des données
  info_ope <- data |>
    dplyr::filter(
      .data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$Code_station_SANDRE,
      .data$code_pt_prelevement,
      .data$OPE_ID,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$OPE_DATE_REALISATION,
      .data$RME_NOM,
      .data$PRO_LIBELLE,
      .data$VAL_LIBELLE,
      .data$QUA_LIBELLE) |>
    dplyr::distinct() |>
    dplyr::mutate(
      OPE_DATE_REALISATION = base::as.Date(
        .data$OPE_DATE_REALISATION,
        format = "%d/%m/%Y"),
      OPE_ID = base::as.numeric(.data$OPE_ID))|>
    dplyr::arrange(.data$Code_station_SANDRE,
                   .data$OPE_DATE_REALISATION) |>

    #Mise en forme avec gt()
    gt::gt() |>
    gt::tab_options(
      table.font.size = 13,            # taille de police
      table.border.top.color = "black",
      table.border.bottom.color = "black",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2)
    ) |>
    gt::cols_label(
      Code_station_SANDRE  = "code_station",
      code_pt_prelevement = "point_prelevement",
      OPE_VERSION_PROTOCOLE_LIBELLE = "version_protocole",
      OPE_DATE_REALISATION = "ope_date",
      RME_NOM ="r\u00e9seau",
      PRO_LIBELLE = "avancement",
      VAL_LIBELLE = "validation",
      QUA_LIBELLE ="qualification"
    ) |>
    gt::cols_align(align = "left") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_column_labels()
    )

  #afficher le tableau mis en forme
  info_ope

}


#' Générer un tableau de disponibilité des données de débit
#'
#' Fonction interne permettant de produire un tableau récapitulatif de la
#' disponibilité des données de débit pour chaque opération.
#'
#' Les valeurs manquantes sont remplacées par le symbole ❌ afin de faciliter
#' leur identification dans les fiches stations.
#'
#' @param data Table contenant les données préparées des opérations.
#'
#' @return Un objet de classe `gt_tbl`.
#'
#' @keywords internal
#' @noRd

dispo_debit <- function(data){

  table_dispo_debit <- data |>
    #création des variables contenant la mise en forme
    dplyr::mutate(
      lib_OPE_DEBIT_MESURE = dplyr::if_else(
        base::is.na(.data$OPE_DEBIT_MESURE),
        "\u274c",
        base::as.character(.data$OPE_DEBIT_MESURE)
      ),
      lib_OPE_DEBIT_STATION_HYDRO = dplyr::if_else(
        base::is.na(.data$OPE_DEBIT_STATION_HYDRO),
        "\u274c",
        base::as.character(.data$OPE_DEBIT_STATION_HYDRO)
      )
    ) |>
    dplyr::select(
      .data$OPE_ID,
      .data$OPE_DATE_REALISATION,
      .data$lib_OPE_DEBIT_MESURE,
      .data$lib_OPE_DEBIT_STATION_HYDRO
    ) |>
    #ranger par ordre croissant de date et d'opération
    dplyr::arrange(.data$OPE_DATE_REALISATION,
                   .data$OPE_ID) |>

    #Mise en forme avec gt()
    gt::gt() |>
    gt::tab_options(
      table.font.size = 13,            # taille de police
      table.border.top.color = "black",
      table.border.bottom.color = "black",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2)
    ) |>
    gt::cols_label(
      OPE_DATE_REALISATION = "ope_date",
      lib_OPE_DEBIT_MESURE = "D\u00e9bit mesur\u00e9",
      lib_OPE_DEBIT_STATION_HYDRO = "D\u00e9bit station hydro"
    ) |>
    gt::cols_align(align = "center") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_column_labels()
    ) |>
    gt::tab_header(
      title = "Disponibilit\u00e9 des donn\u00e9es de d\u00e9bit par op\u00e9ration"
    ) |>
    gt::tab_source_note(
      source_note = gt::md("\u274c **Donn\u00e9e indisponible**")
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_title(groups = "title")
    )

  #retourner le tableau mis en forme
  table_dispo_debit
}

#' Générer un tableau de disponibilité des strates dominantes observées
#'
#' Fonction interne permettant de produire un tableau récapitulatif de la
#' présence des différentes strates végétales et de la strate dominante
#' observées sur chaque transect.
#'
#' Les informations sont regroupées par opération et protocole de suivi afin
#' d'être intégrées dans les fiches stations.
#'
#' Les données manquantes ou non renseignées sont signalées par le symbole ❌.
#'
#' @param data Table contenant les données CARHYCE.
#' @param id_station Code SANDRE de la station.
#'
#' @return Un objet de classe `gt_tbl`.
#'
#' @keywords internal
#' @noRd
dispo_SDO <- function(data,
                      id_station){

  table_dispo_SDO <- data |>
    dplyr::filter(.data$Code_station_SANDRE == id_station) |>
    dplyr::select(
      .data$OPE_ID,
      .data$OPE_DATE_REALISATION,
      .data$OPE_VERSION_PROTOCOLE_LIBELLE,
      .data$TRA_NUM,
      .data$BER_RIVE,
      .data$BER_PRES_ABSENCE_STRATE_ARBOREE,
      .data$BER_PRES_ABSENCE_STRATE_ARBUSTIVE,
      .data$BER_PRES_ABSENCE_STRATE_HERBACEE,
      .data$SDO_LIBELLE
    ) |>
    dplyr::distinct() |>
    #création des variables contenant la mise en forme
    dplyr::mutate(
      OPE_DATE_REALISATION = base::as.Date(
        .data$OPE_DATE_REALISATION,
        format = "%d/%m/%Y"),
      TRA_NUM= base::as.numeric(.data$TRA_NUM),
      OPE_ID= base::as.numeric(.data$OPE_ID),
      SDO_LIBELLE = dplyr::if_else(
        base::is.na(.data$SDO_LIBELLE) | .data$SDO_LIBELLE=="Non Renseign\u00e9" ,
        "\u274c",
        base::as.character(.data$SDO_LIBELLE)
      ),
      BER_PRES_ABSENCE_STRATE_ARBOREE = dplyr::case_when(
        .data$BER_PRES_ABSENCE_STRATE_ARBOREE=="true" ~"Arbor\u00e9e pr\u00e9sente",
        .data$BER_PRES_ABSENCE_STRATE_ARBOREE=="false" ~"Absence",
        TRUE~.data$BER_PRES_ABSENCE_STRATE_ARBOREE),
      BER_PRES_ABSENCE_STRATE_ARBUSTIVE = dplyr::case_when(
        .data$BER_PRES_ABSENCE_STRATE_ARBUSTIVE=="true" ~"Arbustive pr\u00e9sente",
        .data$BER_PRES_ABSENCE_STRATE_ARBUSTIVE=="false" ~"Absence",
        TRUE~.data$BER_PRES_ABSENCE_STRATE_ARBUSTIVE),
      BER_PRES_ABSENCE_STRATE_HERBACEE = dplyr::case_when(
        .data$BER_PRES_ABSENCE_STRATE_HERBACEE=="true" ~"Herbac\u00e9e pr\u00e9sente",
        .data$BER_PRES_ABSENCE_STRATE_HERBACEE=="false" ~"Absence",
        TRUE~.data$BER_PRES_ABSENCE_STRATE_HERBACEE)
    ) |>

    #ranger par ordre croissant de date et d'opération
    dplyr::arrange(.data$OPE_DATE_REALISATION,
                   .data$OPE_ID,
                   .data$TRA_NUM) |>
    dplyr::mutate(
      groupe = base::paste(
        base::format(.data$OPE_DATE_REALISATION, "%d/%m/%Y"),
        "- Op\u00e9ration ",
        .data$OPE_ID,
        "- Protocole ",
        .data$OPE_VERSION_PROTOCOLE_LIBELLE
      )
    ) |>
    dplyr::select(-.data$OPE_DATE_REALISATION, -.data$OPE_ID, -.data$OPE_VERSION_PROTOCOLE_LIBELLE) |>

    #Mise en forme avec gt()
    gt::gt(
      groupname_col = "groupe"
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_row_groups()
    ) |>
    gt::tab_options(
      table.font.size = 12,            # taille de police
      table.border.top.color = "black",
      table.border.bottom.color = "black",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2)
    ) |>
    gt::cols_label(
      BER_RIVE = "Rive",
      BER_PRES_ABSENCE_STRATE_ARBOREE = "Strate arbor\u00e9e",
      BER_PRES_ABSENCE_STRATE_ARBUSTIVE = "Strate arbustive",
      BER_PRES_ABSENCE_STRATE_HERBACEE = "Strate herbac\u00e9e",
      SDO_LIBELLE= "Strate Dominante"
    ) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "black",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = SDO_LIBELLE,
        rows = SDO_LIBELLE == "Aucune"
      )) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "orange",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = SDO_LIBELLE,
        rows = SDO_LIBELLE == "Pas d\'info"
      )) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "red",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = SDO_LIBELLE,
        rows = SDO_LIBELLE == "Herbac\u00e9e"
      )) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "#44a611",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = BER_PRES_ABSENCE_STRATE_ARBOREE,
        rows = BER_PRES_ABSENCE_STRATE_ARBOREE == "Arbor\u00e9e pr\u00e9sente"
      )
    ) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "#44a611",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = BER_PRES_ABSENCE_STRATE_ARBUSTIVE,
        rows = BER_PRES_ABSENCE_STRATE_ARBUSTIVE == "Arbustive pr\u00e9sente"
      )
    ) |>
    gt::tab_style(
      style = gt::cell_text(
        color = "#44a611",
        weight = "bold"
      ),
      locations = gt::cells_body(
        columns = BER_PRES_ABSENCE_STRATE_HERBACEE,
        rows = BER_PRES_ABSENCE_STRATE_HERBACEE == "Herbac\u00e9e pr\u00e9sente"
      )
    ) |>
    gt::cols_align(align = "center") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_column_labels()
    ) |>
    gt::tab_header(
      title = "Pr\u00e9sence des diff\u00e9rents types de strate et strate dominante par transect"
    ) |>
    gt::tab_source_note(
      source_note = gt::md("\u274c **Donn\u00e9e indisponible**")
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_title(groups = "title")
    )

  #retourner le tableau mis en forme
  return(table_dispo_SDO)
}
