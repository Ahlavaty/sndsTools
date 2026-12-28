#' Extraction des actes CCAM dans le PMSI (MCO, PSY, SSR et/ou HAD)
#' et/ou le DCIR
#'
#' @description
#' Cette fonction permet de construire les filtres pour les actes CCAM en
#' prenant compte les variables selon les sources
#'
#' @param actes_ccam character vector Les codes CCAM voulus
#'
#' @param var_name character nom de la variable de filtrage
#'
#' @return character les conditions pour extraire les actes CCAM
#'
#' @keywords internal

build_ccam_conditions <- function(actes_ccam = NULL, var_name = NULL) {
  starts_with_conditions <- glue::glue("{var_name} LIKE '{actes_ccam}%'")
  collapsed_conditions <- paste(starts_with_conditions, collapse = " OR ")
  collapsed_conditions <- glue::glue("({collapsed_conditions})")
  collapsed_conditions
}

#' Filtre des tables par codes CCAM
#' @description
#' Applique `build_ccam_conditions` sur une table:
#'
#' Variable code acte:
#' - `CCAM_COD` dans les tables PMSI T_HADaaA, T_HADaaFM, T_MCOaaFM,
#'  T_MCOaaFMSTC, T_RIPaaFM, T_SSRaaFM, T_SSRaaFMSTC
#' - `CCAM_ACT` dans les tables PMSI T_SSRaaCCAM
#' - `CDC_ACT` dans les tables PMSI T_MCOaaA et T_RIPaaCCAM
#' - `CAM_PRS_IDE` dans la table DCIR ER_CAM_F
#'
#' @param table lazy table de la table d'actes
#'
#' @param actes_ccam character vector des codes ccam à récupérer
#'
#' @param var_name character nom de la colonne stockant les codes actes (change
#' selon les tables, cf dessus)
#'
#' @return lazy table de la table filtrée
#'
#' @keywords internal
filter_table_ccam <- function(
  table,
  actes_ccam = NULL,
  var_name = NULL
) {
  if (is.null(actes_ccam)) {
    return(table)
  }
  ccam_conditions <- build_ccam_conditions(
    actes_ccam,
    var_name
  )
  table |>
    dplyr::filter(dbplyr::sql(ccam_conditions))
}

#' table temporaire des patients
#' @description
#' vérifie `patients_ids_filter` et si `exclude_same_sex_twins= TRUE`
#' retire les jumeaux de même sexe (fonction dans utils.R).
#'
#' Le nom de la table porte l'heure et un nombre aléatoire : deux appels dans
#' la même seconde n'écrasent pas la table de l'autre, que les lazy tables
#' déjà retournées lisent encore.
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param patients_ids_filter data.frame avec les colonnes `BEN_IDT_ANO`,
#' `BEN_NIR_PSA` et éventuellement `BEN_RNG_GEM`
#'
#' @param exclude_same_sex_twins booléen pour retirer les jumeaux de même sexe
#'
#' @return lazy table de la table des patients
#'
#' @keywords internal
create_patients_ids_table <- function(
  conn,
  patients_ids_filter,
  type_extract,
  exclude_same_sex_twins = FALSE
) {
  stopifnot(
    identical(names(patients_ids_filter), c("BEN_IDT_ANO", "BEN_NIR_PSA")) ||
      identical(
        names(patients_ids_filter),
        c("BEN_IDT_ANO", "BEN_NIR_PSA", "BEN_RNG_GEM")
      ),
    !anyDuplicated(patients_ids_filter)
  )
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  # le random_suffix est mis si jamais on utilise un purr pour extraire
  # plusieurs sous-cohortes
  random_suffix <- sprintf("%04d", sample.int(9999, 1))
  patients_ids_table_name <- glue::glue(
    "TMP_PATIENTS_IDS_{timestamp}_{type_extract}_{random_suffix}"
  )
  DBI::dbWriteTable(
    conn,
    patients_ids_table_name,
    patients_ids_filter,
    temporary = TRUE,
    overwrite = TRUE
  )
  patients_ids_table <- dplyr::tbl(conn, patients_ids_table_name)

  if (exclude_same_sex_twins) {
    twins_ids <- patients_ids_table |>
      dplyr::inner_join(
        get_nir_same_sex_twins(conn, nir_filter = patients_ids_table),
        by = "BEN_NIR_PSA"
      ) |>
      dplyr::distinct(BEN_IDT_ANO, TOP_JUMEAUX)
    patients_ids_table <- patients_ids_table |>
      dplyr::left_join(twins_ids, by = "BEN_IDT_ANO") |>
      dplyr::filter(is.na(TOP_JUMEAUX)) |>
      dplyr::select(-TOP_JUMEAUX)
  }
  patients_ids_table
}

#' Filtre sur les patients voulus (`patients_ids_filter`) pour les tables PMSI
#'
#' @description
#' Joint la table des identifiants patients sur `NIR_ANO_17` = `BEN_NIR_PSA`
#' et remplace `NIR_ANO_17` par `BEN_IDT_ANO`
#'
#' @param table lazy table Une table PMSI contenant `NIR_ANO_17`.
#'
#' @param patients_ids_table lazy table (Optionnel). La table temporaire des
#' identifiants patients
#'
#' @return lazy table La table filtrée.
#'
#' @keywords internal
filter_pmsi_patients <- function(table, patients_ids_table = NULL) {
  if (is.null(patients_ids_table)) {
    return(table)
  }
  # no ben_rng_gem in PMSI
  patients_ids_pmsi <- patients_ids_table |>
    dplyr::select(BEN_IDT_ANO, BEN_NIR_PSA) |>
    dplyr::distinct()
  table |>
    dplyr::inner_join(
      patients_ids_pmsi,
      by = c("NIR_ANO_17" = "BEN_NIR_PSA")
    ) |>
    dplyr::select(-NIR_ANO_17)
}


#' Ouvre les tables PMSI et vérification de leur existence
#' notamment pour les tables mensuelles si la table annuelle n'existe
#' pas encore
#' @description
#' Ouvre les tables annuelles `T_{source}{aa}{suffixe}` ou si la table annuelle
#' de chaînage (`C`) n'existe pas et que `use_monthly_tables = TRUE`,
#' la fonction cherche la version la plus récente `T_{source}{aa}_{mm}C`,
#' La recherche n'est faite que pour l'année n et l'année n-1
#' (les tables annuelles étant chargées vers l'été de l'année n+1).
#'
#' @param conn DBI connection
#'
#' @param source character Le champ PMSI ("MCO", "SSR", "RIP" ou "HAD").
#'
#' @param year integer de l'année des tables
#'
#' @param table_suffixes character vector suffixes des tables,
#' doit contenir la table "C"
#'
#' @param use_monthly_tables booléen pour utiliser les tables mensuelles si les
#' tables annuelles ne sont pas encore disponibles. Défaut à `FALSE`
#'
#' @return list `tables` // les lazy tables nommées par suffixe (`NULL` si
#' absente)
#' `status` // un data.frame (source, year, table_name, exists, month) :
#' `table_name` est le nom annuel, `month` le mois des tables mensuelles
#' utilisées (`NA` pour les tables annuelles)
#'
#' @keywords internal
# TODO à mettre dans le utils pour l'utiliser avec les fonctions extract_stays ?

open_pmsi_tables <- function(
  conn,
  source,
  year,
  table_suffixes,
  use_monthly_tables = FALSE
) {
  formatted_year <- sprintf("%02d", year %% 100)
  open_tables <- function(prefix) {
    tables <- lapply(table_suffixes, function(table_suffix) {
      tbl_oracle_if_exists(conn, paste0(prefix, table_suffix))
    })
    names(tables) <- table_suffixes
    tables
  }

  tables <- open_tables(glue::glue("T_{source}{formatted_year}"))
  month <- NA_integer_
  current_year <- lubridate::year(Sys.Date())

  # Partie sur les tables mensuelles
  if (
    use_monthly_tables &&
      is.null(tables[["C"]]) &&
      year >= current_year - 1
  ) {
    for (candidate_month in 12:1) {
      monthly_prefix <- glue::glue(
        "T_{source}{formatted_year}_{sprintf('%02d', candidate_month)}"
      )
      if (!is.null(tbl_oracle_if_exists(conn, paste0(monthly_prefix, "C")))) {
        month <- candidate_month
        tables <- open_tables(monthly_prefix)
        break
      } else {
        print(glue::glue("la table {monthly_prefix} n'est pas retrouvée"))
      }
    }
  }

  tables_status <- data.frame(
    source = source,
    year = year,
    table_name = as.character(
      glue::glue("T_{source}{formatted_year}{table_suffixes}")
    ),
    exists = !vapply(tables, is.null, logical(1)),
    month = month,
    stringsAsFactors = FALSE
  )
  list(tables = tables, status = tables_status)
}

#' Extraction des actes CCAM PMSI
#' @description
#' Cette fonction a pour but de construire les conditions pour extraires les
#' actes codés en CCAM dans le PMSI dont les dates `DATE_ACTE` sont
#' comprises entre `start_date` et `end_date`.
#' Pour les tables PMSI, la date est calculé par delta en date d'entrée et
#' variable `délai depuis la date d'entrée du séjour` => Renommé `DAT_ACTE`
#'  La variable delta a plusieurs noms selon la source:
#' -- `ENT_DAT_DEL` pour T_MCOaaA et T_RIPaaCCAM
#' -- `DEL_DAT_ENT` pour T_HADaaA, T_MCOaaFMSTC, T_SSRaaFMSTC, T_MCOaaFM,
#' T_SSRaaFM, T_RIPaaFM et T_HADaaFM
#' -- `CCAM_DEL_ENT_UM` pour T_SSRaaCCAM
#' La variable entrée séjour prise sera:
#' -- `EXE_SOI_DTD` pour T_MCOaaC, T_SSRaaC, T_HADaaC, T_RIPaaC, T_MCOaaFASTC
#' et T_SSRaaFASTC
#'
#' La table T_SSRaaA contient les actes avant 2009, pas traité ici et ne
#' contient pas la date exacte de l'acte
#'
#' Variable code acte:
#' - `CCAM_COD` dans les tables PMSI T_HADaaA, T_HADaaFM, T_MCOaaFM,
#'  T_MCOaaFMSTC, T_RIPaaFM, T_SSRaaFM, T_SSRaaFMSTC
#' - `CCAM_ACT` dans les tables PMSI T_SSRaaCCAM
#' - `CDC_ACT` dans les tables PMSI T_MCOaaA et T_RIPaaCCAM
#'
#'
#' Attention il peut y avoir des doublons => `filter_doublon` = TRUE filtre
#' automatiquement les actes sur
#'
#' L'unité statistique est l'acte, la fonction extrait également les
#' informations permettant de relier les actes à:
#'
#'  - Un séjour si acte PMSI en hospitalisation (HDJ inclus)
#'  T_MCOaaFM // T_MCOaaA => (`ETA_NUM`, `RSA_NUM`) => T_MCOaaB => T_MCOaaC
#'  T_RIPaaFM => (`ETA_NUM_EPMSI`, `RIP_NUM`) => T_RIPaaRSA => T_RIPaaC
#'  T_RIPaaCCAM => (`ETA_NUM_EPMSI`, `RIP_NUM`) => T_RIPaaRSA => T_RIPaaC
#'  T_HADaaA // T_HADaaFM => (`ETA_NUM_EPMSI`, `RHAD_NUM`) => T_HADaaB
#'  T_SSRaaFM // T_SSRaaCCAM => (`ETA_NUM`, `RHA_NUM`) => T_SSRaaB => T_SSRaaC
#'
#'  - Une consultations externes si actes PMSI en consultation externes
#'  T_MCOaaFMSTC => (`ETA_NUM`, `SEQ_NUM`) => T_MCOaaFASTC
#'  T_SSRaaFMSTC => (`ETA_NUM`, `SEQ_NUM`) => T_SSRaaFASTC
#'
#' @details
#' Les actes sont filtrés selon les actes CCAM (Classification CCAM de la CNAM)
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param start_date Date début de la période sur laquelle extraire les actes
#'
#' @param end_date Date fin de la période sur laquelle extraire les actes
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire. La requête est effectuée par préfixe : Par exemple, si
#' GAQD est renseigné, tous les codes commençant par GAQD sont extraits.
#' Défaut à `NULL`
#'
#' @param ccam_source source à extraire. Défaut c('MCO'). Valeur accepté:
#' 'MCO', 'HAD', SSR' et 'RIP'
#'
#' @param filter_duplicate booléen pour supprimer les lignes dupliquées
#' (sur date et identité patient). Défaut à `TRUE`
#'
#' @param patients_ids_filter data.frame (Optionnel). Un data.frame contenant
#' les paires d'identifiants des patients pour lesquels les consultations
#' doivent être extraites. Les colonnes de ce data.frame doivent être
#' `BEN_IDT_ANO` et `BEN_NIR_PSA` (en majuscules). Les `BEN_NIR_PSA` doivent
#' être tous les `BEN_NIR_PSA` associés aux "BEN_IDT_ANO" fournis. Si
#' `patients_ids` n'est pas fourni, les consultations de tous les patients sont
#' extraites. Défaut à `NULL`.
#'
#' @param exclude_same_sex_twins booléen pour supprimer les jumeaux de même sexe
#' utile notamment si on veut faire des études PMSI - DCIR étant donné
#' l'impossibilité de les différencier dans le PMSI
#'
#' @param recup_idt_ano booléen pour chosir ou non de récupérer les idt_ano des
#' patients (non présents nativement dans le pmsi). Pour être juste nécessite
#' exclusion des jumeaux de même sexe (indifférenciable dans le PMSI)
#'
#' @param use_monthly
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#'   inclure dans le résultat. Défaut à `NULL`.
#'   ### NON IMPLEMENTE ENCORE ###
#'
#'
#' @return lazy table contenant les séjours hospitaliers.Attention:
#' Les lignes des tables MCO B et C peuvent être dupliquées. Les colonnes sont
#' les suivantes:
#' - `SOURCE_ACTE` : Source de provenance de l'acte dans le SNDS ('MCO', 'DCIR',
#' 'HAD', SSR' ou 'RIP' )
#' - `TABLE_ACTE` : Table de provenance de l'acte (ex. `T_MCOaaA`)
#' - `BEN_IDT_ANO` : Identifiant bénéficiaire anonymisé (seulement si
#'   patient_ids non nul ou `recup_idt_ano` FAlSE)
#' - `NIR_ANO_17` : NIR anonymisé
#' - `CCAM_COD` : Code CCAM de l'acte (7 caractères)
#' - `ACV_ACT` : Code activité de l'acte (1 = geste principal, 2 = 2ème geste
#' 3 = 3ème geste, 4 = anesthésie, 5 = surveillance CEC)
#' - `DAT_ACTE` : Date de l'acte CCAM (calcul ci-dessus selon variables de la
#' source)
#' - `EXE_SOI_DTD` : Date de début du séjour H / consultation externe
#' - `EXE_SOI_DTF` : Date de fin du séjour H / consultation externe
#' - `ETA_NUM` : Numéro FINESS e-PMSI
#' - `RSA_NUM` : N° d'index du RSA (MCO)
#' - `SEQ_NUM` : N° séquentiel de la consultation externe (MCO et SSR)
#' - `RHA_NUM`, `RHS_NUM` : N° du séjour et du RHS (SSR)
#' - `RIP_NUM` : N° du séjour (RIP)
#' - `RHAD_NUM` : N° du séjour (HAD)
#' - `SEJ_NUM` : N° de séjour (MCO)
#' - `SEJ_NBJ` : Nombre de jours de séjour (MCO)
#' - `DGN_PAL` : Diagnostic principal (MCO)
#' - `DGN_REL` : Diagnostic relié (MCO)
#' - `GRG_GHM` : Groupe homogène de malades (MCO)
#' - `BDI_DEP` : Département de résidence (MCO)
#' - `BDI_COD` : Code géographique de résidence (MCO)
#' - `COD_SEX` : Sexe (MCO)
#' - `AGE_ANN` : Age en années (MCO)
#' - `AGE_JOU` : Age en jours (MCO)
#' - colonnes éventuellement ajoutés par `sup_columns`

extract_ccam_acte_pmsi <- function(
  conn,
  start_date,
  end_date,
  code_actes = NULL,
  ccam_source = c("MCO"),
  filter_duplicate = TRUE,
  patients_ids_filter = NULL,
  exclude_same_sex_twins = FALSE,
  recup_idt_ano = TRUE,
  use_monthly_tables = TRUE,
  sup_columns = NULL
) {
  stopifnot(
    inherits(conn, "DBIConnection"),
    !is.null(start_date),
    !is.null(end_date),
    inherits(start_date, "Date"),
    inherits(end_date, "Date"),
    start_date <= end_date,
    is.logical(filter_duplicate),
    is.logical(exclude_same_sex_twins),
    length(ccam_source) > 0,
    all(ccam_source %in% c("MCO", "SSR", "RIP", "HAD"))
  )
  if (is.null(code_actes) && is.null(patients_ids_filter)) {
    stop(
      "Renseigner au moins un filtre : `code_actes` ou `patients_ids_filter`."
    )
  }
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

  if (!is.null(patients_ids_filter)) {
    stopifnot(
      identical(
        names(patients_ids_filter),
        c("BEN_IDT_ANO", "BEN_NIR_PSA", "BEN_RNG_GEM")
      ),
      !anyDuplicated(patients_ids_filter)
    )
    patients_ids_table_name <- glue::glue("TMP_PATIENTS_IDS_{timestamp}")
    DBI::dbWriteTable(
      conn,
      patients_ids_table_name,
      patients_ids_filter,
      temporary = TRUE,
      overwrite = TRUE
    )
  }
  start_year <- lubridate::year(start_date)
  end_year <- lubridate::year(end_date)
  formatted_start_date <- format(start_date, "%Y-%m-%d")
  formatted_end_date <- format(end_date, "%Y-%m-%d")

  if (!is.null(code_actes)) {
    print(
      glue::glue(
        "Extracting CCAM acts starting with {paste(code_actes, collapse = ' or ')} from {paste(ccam_source, collapse = ', ')}" # nolint
      )
    )
  } else {
    print(
      glue::glue(
        "Extracting all CCAM acts from {paste(ccam_source, collapse = ', ')} for patients_ids_filter" # nolint
      )
    )
  }
  if (is.null(patients_ids_filter)) {
    patient_id <- "NIR_ANO_17"
  } else {
    patient_id <- "BEN_IDT_ANO"
  }

  output_columns <- c(
    "SOURCE_ACTE",
    "TABLE_ACTE",
    patient_id,
    "CCAM_COD",
    "ACV_ACT",
    "DAT_ACTE",
    "EXE_SOI_DTD",
    "EXE_SOI_DTF",
    "ETA_NUM",
    "RSA_NUM",
    "SEQ_NUM",
    "RHA_NUM",
    "RHS_NUM",
    "RIP_NUM",
    "RHAD_NUM",
    "SEJ_NUM",
    "SEJ_NBJ",
    "DGN_PAL",
    "DGN_REL",
    "GRG_GHM",
    "BDI_DEP",
    "BDI_COD",
    "COD_SEX",
    "AGE_ANN",
    "AGE_JOU"
  )
  output_columns_types <- c(
    SOURCE_ACTE = "character",
    TABLE_ACTE = "character",
    NIR_ANO_17 = "character",
    CCAM_COD = "character",
    ACV_ACT = "character",
    DAT_ACTE = "Date",
    EXE_SOI_DTD = "Date",
    EXE_SOI_DTF = "Date",
    ETA_NUM = "character",
    RSA_NUM = "character",
    SEQ_NUM = "character",
    RHA_NUM = "character",
    RHS_NUM = "character",
    RIP_NUM = "character",
    RHAD_NUM = "character",
    SEJ_NUM = "character",
    SEJ_NBJ = "numeric",
    DGN_PAL = "character",
    DGN_REL = "character",
    GRG_GHM = "character",
    BDI_DEP = "character",
    BDI_COD = "character",
    COD_SEX = "character",
    AGE_ANN = "numeric",
    AGE_JOU = "numeric"
  )
  sup_columns <- setdiff(
    sup_columns,
    c(
      output_columns,
      "NIR_ANO_17",
      "BEN_IDT_ANO",
      "PRIORITE_ACTE",
      "TOP_JUMEAUX"
    )
  )
  if (length(sup_columns) == 0) {
    sup_columns <- NULL
  }
  extract_ccam_pmsi_year <- list(
    MCO = extract_ccam_mco_year,
    SSR = extract_ccam_ssr_year,
    RIP = extract_ccam_rip_year,
    HAD = extract_ccam_had_year
  )
}

# nolint start
#' Extraction des actes CCAM du PMSI // MCO
#'
#' @description
#' Concerne les tables
#' T_MCOaaFM, T_MCOaaA et T_MCOaaFMSTC
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param year integer représentant l'année de la table PMSI
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire. La requête est effectuée par préfixe : Par exemple, si
#' GAQD est renseigné, tous les codes commençant par GAQD sont extraits.
#' Défaut à `NULL`
#'
#' @param formatted_start_date character date de début après formattage dans
#' la fonction principale
#'
#' @param formatted_end_date character date de fin après formattage dans
#' la fonction principale
#'
#' @param patients_ids_table lazy table des identifiants patients (si filtrage à effectuer)
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#'   inclure dans le résultat. Défaut à `NULL`.
#'   ### NON IMPLEMENTE ENCORE ###
#'
#' @param use_monthly_tables default `FALSE`, utilisation des tables mensuelles
#' PMSI si table annuelle non disponible sur la période de travail
#'
#' @return list `$actes` list de lazy tables // `$status` savoir si les tables
#' sont ouvrables ou absentes
#'
#' @keywords internal
# nolint end
extract_ccam_mco_year <- function(
  conn,
  year,
  code_actes = NULL,
  formatted_start_date,
  formatted_end_date,
  patients_ids_table = NULL,
  sup_columns = NULL,
  use_monthly_tables = FALSE
) {
  exe_soi_dtd_condition <- glue::glue(
    "EXE_SOI_DTD <= DATE '{formatted_end_date}'
    AND (EXE_SOI_DTF >= DATE '{formatted_start_date}' OR EXE_SOI_DTF IS NULL)"
  )
  opened <- open_pmsi_tables(
    conn,
    "SSR",
    year,
    c("B", "C", "A", "FM", "CSTC", "FMSTC")
  )
  t_mco <- opened$tables

  actes <- list()

  # B (Séjour) et C (Date des séjours)
  if (!is.null(t_mco$B) && !is.null(t_mco$C)) {
    mco_stays_b <-
      t_mco$B |>
      filter_pmsi_quality("MCO", "B", year) |>
      dplyr::select(
        ETA_NUM,
        RSA_NUM,
        SEJ_NBJ,
        DGN_PAL,
        DGN_REL,
        GRG_GHM,
        BDI_DEP,
        BDI_COD,
        COD_SEX,
        AGE_ANN,
        AGE_JOU
      ) |>
      dplyr::distinct()

    mco_stays <-
      t_mco$C |>
      filter_pmsi_quality("MCO", "C", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(
        ETA_NUM,
        RSA_NUM,
        NIR_ANO_17,
        EXE_SOI_DTD,
        EXE_SOI_DTF,
        SEJ_NUM
      ) |>
      dplyr::inner_join(mco_stays_b, by = c("ETA_NUM", "RSA_NUM")) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()
  }
  # A (Table des actes CCAM associé à une hospitalisation)

  if (!is.null(t_mco$A)) {
    actes$mco_a <-
      t_mco$A |>
      filter_table_ccam(code_actes, "CDC_ACT") |>
      dplyr::select(dplyr::any_of(c(
        "ETA_NUM",
        "RSA_NUM",
        "CDC_ACT",
        "ACV_ACT",
        "ENT_DAT_DEL",
        sup_columns
      ))) |>
      dplyr::inner_join(mco_stays, by = c("ETA_NUM", "RSA_NUM")) |>
      dplyr::mutate(
        SOURCE_ACTE = "MCO",
        TABLE_ACTE = "T_MCOaaA",
        PRIORITE_ACTE = 1L,
        CCAM_COD = substr(CDC_ACT, 1L, 7L),
        DAT_ACTE = EXE_SOI_DTD + as.integer(ENT_DAT_DEL)
      )
  }

  # FM (fichier facturation pmsi actes CCAM)

  if (!is.null(t_mco$FM)) {
    actes$mco_fm <-
      t_mco$FM |>
      filter_table_ccam(code_actes, "CCAM_COD") |>
      dplyr::select(dplyr::any_of(c(
        "ETA_NUM",
        "RSA_NUM",
        "CCAM_COD",
        "ACV_ACT",
        "DEL_DAT_ENT",
        sup_columns
      ))) |>
      dplyr::inner_join(mco_stays, by = c("ETA_NUM", "RSA_NUM")) |>
      dplyr::mutate(
        SOURCE_ACTE = "MCO",
        TABLE_ACTE = "T_MCOaaFM",
        PRIORITE_ACTE = 2L,
        CCAM_COD = substr(CCAM_COD, 1L, 7L),
        DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
      )
  }

  # CSTC (consulations externes dates), FMSTC (tables actes des consultations externes) et FASTC (tables données patients) # nolint
  if (!is.null(t_mco$CSTC) && !is.null(t_mco$FMSTC)) {
    mco_ace <-
      t_mco$CSTC |>
      filter_pmsi_quality("MCO", "CSTC", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(ETA_NUM, SEQ_NUM, NIR_ANO_17, EXE_SOI_DTD, EXE_SOI_DTF) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()
    if (!is.null(t_mco$FASTC)) {
      mco_ace <- mco_ace |>
        dplyr::left_join(
          t_mco$FASTC |>
            dplyr::select(
              ETA_NUM,
              SEQ_NUM,
              AGE_ANN,
              COD_SEX,
              BDI_DEP,
              BDI_COD
            ) |> # nolint
            dplyr::distinct(),
          by = c("ETA_NUM", "SEQ_NUM")
        )
    }
    actes$mco_fmstc <-
      t_mco$FMSTC |>
      filter_table_ccam(code_actes, "CCAM_COD") |>
      dplyr::select(dplyr::any_of(c(
        "ETA_NUM",
        "SEQ_NUM",
        "CCAM_COD",
        "ACV_ACT",
        "DEL_DAT_ENT",
        sup_columns
      ))) |>
      dplyr::inner_join(mco_ace, by = c("ETA_NUM", "SEQ_NUM")) |>
      dplyr::mutate(
        SOURCE_ACTE = "MCO",
        TABLE_ACTE = "T_MCOaaFMSTC",
        PRIORITE_ACTE = 3L,
        CCAM_COD = substr(CCAM_COD, 1L, 7L),
        DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
      )
  }

  list(actes = unname(actes), status = opened$status)
}

# nolint start
#' Extraction des actes CCAM du PMSI // SSR
#'
#' @description
#' Concerne les tables T_SSRaaCCAM, T_SSRaaFM et T_SSRaaFMSTC
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param year integer représentant l'année de la table PMSI
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire. La requête est effectuée par préfixe : Par exemple, si
#' GAQD est renseigné, tous les codes commençant par GAQD sont extraits.
#' Défaut à `NULL`
#'
#' @param formatted_start_date character date de début après formattage dans
#' la fonction principale
#'
#' @param formatted_end_date character date de fin après formattage dans
#' la fonction principale
#'
#' @param patients_ids_table lazy table des identifiants patients (si filtrage à effectuer)
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#'   inclure dans le résultat. Défaut à `NULL`.
#'   ### NON IMPLEMENTE ENCORE ###
#'
#' @param use_monthly_tables default `FALSE`, utilisation des tables mensuelles
#' PMSI si table annuelle non disponible sur la période de travail
#'
#' @return list `$actes` list de lazy tables // `$status` savoir si les tables
#' sont ouvrables ou absentes
#'
#' @keywords internal
# nolint end

extract_ccam_ssr_year <- function(
  conn,
  year,
  code_actes = NULL,
  formatted_start_date,
  formatted_end_date,
  patients_ids_table = NULL,
  sup_columns = NULL,
  use_monthly_tables = FALSE
) {
  exe_soi_dtd_condition <- glue::glue(
    "EXE_SOI_DTD <= DATE '{formatted_end_date}'
    AND (EXE_SOI_DTF >= DATE '{formatted_start_date}' OR EXE_SOI_DTF IS NULL)"
  )
  opened <- open_pmsi_tables(
    conn,
    "SSR",
    year,
    c("B", "C", "CCAM", "FM", "CSTC", "FMSTC", "FASTC"),
    use_monthly_tables
  )
  t_ssr <- opened$tables
  actes <- list()

  # C (Date des séjours)
  if (!is.null(t_ssr$C)) {
    ssr_stays <-
      t_ssr$C |>
      filter_pmsi_quality("SSR", "C", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(ETA_NUM, RHA_NUM, NIR_ANO_17, EXE_SOI_DTD, EXE_SOI_DTF) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()

    # B (Séjour) et CCAM ( actes CCAM)
    if (!is.null(t_ssr$B) && !is.null(t_ssr$CCAM)) {
      ssr_rhs <-
        t_ssr$B |>
        filter_pmsi_quality("SSR", "B", year) |>
        dplyr::select(ETA_NUM, RHA_NUM, RHS_NUM, RHS_ANT_SEJ_ENT, SEJ_ANT) |>
        dplyr::distinct()

      actes$ssr_ccam <-
        t_ssr$CCAM |>
        filter_table_ccam(code_actes, "CCAM_ACT") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM",
          "RHA_NUM",
          "RHS_NUM",
          "CCAM_ACT",
          "CCAM_COD_ACT",
          "CCAM_DEL_ENT_UM",
          sup_columns
        ))) |>
        dplyr::inner_join(ssr_rhs, by = c("ETA_NUM", "RHA_NUM", "RHS_NUM")) |>
        dplyr::inner_join(ssr_stays, by = c("ETA_NUM", "RHA_NUM")) |>
        dplyr::mutate(
          SOURCE_ACTE = "SSR",
          TABLE_ACTE = "T_SSRaaCCAM",
          PRIORITE_ACTE = 1L,
          CCAM_COD = substr(CCAM_ACT, 1L, 7L),
          ACV_ACT = CCAM_COD_ACT,
          DAT_ACTE = EXE_SOI_DTD +
            as.integer(RHS_ANT_SEJ_ENT) -
            as.integer(SEJ_ANT) +
            as.integer(CCAM_DEL_ENT_UM)
        )
    }

    # FM  (fichier facturation pmsi actes CCAM)
    if (!is.null(t_ssr$FM)) {
      actes$ssr_fm <-
        t_ssr$FM |>
        filter_table_ccam(code_actes, "CCAM_COD") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM",
          "RHA_NUM",
          "CCAM_COD",
          "ACV_ACT",
          "DEL_DAT_ENT",
          sup_columns
        ))) |>
        dplyr::inner_join(ssr_stays, by = c("ETA_NUM", "RHA_NUM")) |>
        dplyr::mutate(
          SOURCE_ACTE = "SSR",
          TABLE_ACTE = "T_SSRaaFM",
          PRIORITE_ACTE = 2L,
          CCAM_COD = substr(CCAM_COD, 1L, 7L),
          DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
        )
    }
  }

  # CSTC (consulations externes dates), FMSTC (tables actes des consultations externes) et FASTC (tables données patients) # nolint
  if (!is.null(t_ssr$CSTC) && !is.null(t_ssr$FMSTC)) {
    ssr_ace <-
      t_ssr$CSTC |>
      filter_pmsi_quality("SSR", "CSTC", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(ETA_NUM, SEQ_NUM, NIR_ANO_17, EXE_SOI_DTD, EXE_SOI_DTF) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()

    if (!is.null(t_ssr$FASTC)) {
      ssr_ace <- ssr_ace |>
        dplyr::left_join(
          t_ssr$FASTC |>
            dplyr::select(
              ETA_NUM,
              SEQ_NUM,
              AGE_ANN,
              COD_SEX,
              BDI_DEP,
              BDI_COD
            ) |> # nolint
            dplyr::distinct(),
          by = c("ETA_NUM", "SEQ_NUM")
        )
    }

    actes$ssr_fmstc <-
      t_ssr$FMSTC |>
      filter_table_ccam(code_actes, "CCAM_COD") |>
      dplyr::select(dplyr::any_of(c(
        "ETA_NUM",
        "SEQ_NUM",
        "CCAM_COD",
        "ACV_ACT",
        "DEL_DAT_ENT",
        sup_columns
      ))) |>
      dplyr::inner_join(ssr_ace, by = c("ETA_NUM", "SEQ_NUM")) |>
      dplyr::mutate(
        SOURCE_ACTE = "SSR",
        TABLE_ACTE = "T_SSRaaFMSTC",
        PRIORITE_ACTE = 3L,
        CCAM_COD = substr(CCAM_COD, 1L, 7L),
        DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
      )
  }

  list(
    actes = unname(actes),
    status = opened$status
  )
}

# nolint start
#' Extraction des actes CCAM du PMSI // RIM-P (psychiatrie)
#'
#' @description
#' Concerne les tables T_RIPaaCCAM et T_RIPaaFM
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param year integer représentant l'année de la table PMSI
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire. La requête est effectuée par préfixe : Par exemple, si
#' GAQD est renseigné, tous les codes commençant par GAQD sont extraits.
#' Défaut à `NULL`
#'
#' @param formatted_start_date character date de début après formattage dans
#' la fonction principale
#'
#' @param formatted_end_date character date de fin après formattage dans
#' la fonction principale
#'
#' @param patients_ids_table lazy table des identifiants patients (si filtrage à effectuer)
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#'   inclure dans le résultat. Défaut à `NULL`.
#'   ### NON IMPLEMENTE ENCORE ###
#'
#' @param use_monthly_tables default `FALSE`, utilisation des tables mensuelles
#' PMSI si table annuelle non disponible sur la période de travail
#'
#' @return list `$actes` list de lazy tables // `$status` savoir si les tables
#' sont ouvrables ou absentes
#'
#' @keywords internal
# nolint end

extract_ccam_rip_year <- function(
  conn,
  year,
  code_actes = NULL,
  formatted_start_date,
  formatted_end_date,
  patients_ids_table = NULL,
  sup_columns = NULL,
  use_monthly_tables = FALSE
) {
  exe_soi_dtd_condition <- glue::glue(
    "EXE_SOI_DTD <= DATE '{formatted_end_date}'
    AND (EXE_SOI_DTF >= DATE '{formatted_start_date}' OR EXE_SOI_DTF IS NULL)"
  )
  opened <- open_pmsi_tables(
    conn,
    "RIP",
    year,
    c("C", "CCAM", "FM"),
    use_monthly_tables
  )
  t_rip <- opened$tables
  actes <- list()

  # C (Date des séjours)
  if (!is.null(t_rip$C)) {
    rip_stays <-
      t_rip$C |>
      filter_pmsi_quality("RIP", "C", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(
        ETA_NUM_EPMSI,
        RIP_NUM,
        NIR_ANO_17,
        EXE_SOI_DTD,
        EXE_SOI_DTF
      ) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()

    # CCAM (tables actes CCAM)
    if (!is.null(t_rip$CCAM)) {
      actes$rip_ccam <-
        t_rip$CCAM |>
        filter_table_ccam(code_actes, "CDC_ACT") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM_EPMSI",
          "RIP_NUM",
          "CDC_ACT",
          "ACV_ACT",
          "ENT_DAT_DEL",
          sup_columns
        ))) |>
        dplyr::inner_join(rip_stays, by = c("ETA_NUM_EPMSI", "RIP_NUM")) |>
        dplyr::rename(ETA_NUM = ETA_NUM_EPMSI) |>
        dplyr::mutate(
          SOURCE_ACTE = "RIP",
          TABLE_ACTE = "T_RIPaaCCAM",
          PRIORITE_ACTE = 1L,
          CCAM_COD = substr(CDC_ACT, 1L, 7L),
          DAT_ACTE = EXE_SOI_DTD + as.integer(ENT_DAT_DEL)
        )
    }

    # FM (fichier facturation pmsi actes CCAM)
    if (!is.null(t_rip$FM)) {
      actes$rip_fm <-
        t_rip$FM |>
        filter_table_ccam(code_actes, "CCAM_COD") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM_EPMSI",
          "RIP_NUM",
          "CCAM_COD",
          "ACV_ACT",
          "DEL_DAT_ENT",
          sup_columns
        ))) |>
        dplyr::inner_join(rip_stays, by = c("ETA_NUM_EPMSI", "RIP_NUM")) |>
        dplyr::rename(ETA_NUM = ETA_NUM_EPMSI) |>
        dplyr::mutate(
          SOURCE_ACTE = "RIP",
          TABLE_ACTE = "T_RIPaaFM",
          PRIORITE_ACTE = 2L,
          CCAM_COD = substr(CCAM_COD, 1L, 7L),
          DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
        )
    }
  }

  list(actes = unname(actes), status = opened$status)
}

# nolint start
#' Extraction des actes CCAM du PMSI // HAD
#'
#' @description
#' Concerne les tables T_HADaaA et T_HADaaFM
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param year integer représentant l'année de la table PMSI
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire. La requête est effectuée par préfixe : Par exemple, si
#' GAQD est renseigné, tous les codes commençant par GAQD sont extraits.
#' Défaut à `NULL`
#'
#' @param formatted_start_date character date de début après formattage dans
#' la fonction principale
#'
#' @param formatted_end_date character date de fin après formattage dans
#' la fonction principale
#'
#' @param patients_ids_table lazy table des identifiants patients (si filtrage à effectuer)
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#'   inclure dans le résultat. Défaut à `NULL`.
#'   ### NON IMPLEMENTE ENCORE ###
#'
#' @param use_monthly_tables default `FALSE`, utilisation des tables mensuelles
#' PMSI si table annuelle non disponible sur la période de travail
#'
#' @return list `$actes` list de lazy tables // `$status` savoir si les tables
#' sont ouvrables ou absentes
#'
#' @keywords internal
# nolint end

extract_ccam_had_year <- function(
  conn,
  year,
  code_actes = NULL,
  formatted_start_date,
  formatted_end_date,
  patients_ids_table = NULL,
  sup_columns = NULL,
  use_monthly_tables = FALSE
) {
  exe_soi_dtd_condition <- glue::glue(
    "EXE_SOI_DTD <= DATE '{formatted_end_date}'
    AND (EXE_SOI_DTF >= DATE '{formatted_start_date}' OR EXE_SOI_DTF IS NULL)"
  )
  opened <- open_pmsi_tables(
    conn,
    "HAD",
    year,
    c("B", "C", "A", "FM"),
    use_monthly_tables
  )
  t_had <- opened$tables
  actes <- list()
  # C (Date des séjours)
  if (!is.null(t_had$C)) {
    had_stays <-
      t_had$C |>
      filter_pmsi_quality("HAD", "C", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(
        ETA_NUM_EPMSI,
        RHAD_NUM,
        NIR_ANO_17,
        EXE_SOI_DTD,
        EXE_SOI_DTF
      ) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()

    # A (tables actes) et B (séjour)
    if (!is.null(t_had$B) && !is.null(t_had$A)) {
      had_sub_sequences <-
        t_had$B |>
        dplyr::select(
          ETA_NUM_EPMSI,
          RHAD_NUM,
          SEQ_NUM,
          SSEQ_NUM,
          SEQ_SEJ_NBJ,
          SSEQ_SEQ_NBJ
        ) |>
        dplyr::distinct()

      actes$had_a <-
        t_had$A |>
        filter_table_ccam(code_actes, "CCAM_COD") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM_EPMSI",
          "RHAD_NUM",
          "SEQ_NUM",
          "SSEQ_NUM",
          "CCAM_COD",
          "ACT_COD",
          "DEL_DEB_SSEQ",
          sup_columns
        ))) |>
        dplyr::inner_join(
          had_sub_sequences,
          by = c("ETA_NUM_EPMSI", "RHAD_NUM", "SEQ_NUM", "SSEQ_NUM")
        ) |>
        dplyr::inner_join(had_stays, by = c("ETA_NUM_EPMSI", "RHAD_NUM")) |>
        # SEQ_NUM HAD = numéro de séquence != SEQ_NUM des consultations externes en sortie # nolint
        dplyr::select(-SEQ_NUM, -SSEQ_NUM) |>
        dplyr::rename(ETA_NUM = ETA_NUM_EPMSI) |>
        dplyr::mutate(
          SOURCE_ACTE = "HAD",
          TABLE_ACTE = "T_HADaaA",
          PRIORITE_ACTE = 1L,
          CCAM_COD = substr(CCAM_COD, 1L, 7L),
          ACV_ACT = ACT_COD,
          DAT_ACTE = EXE_SOI_DTD +
            as.integer(SEQ_SEJ_NBJ) +
            as.integer(SSEQ_SEQ_NBJ) +
            as.integer(DEL_DEB_SSEQ)
        )
    }

    # FM (fichier facturation pmsi actes CCAM)
    if (!is.null(t_had$FM)) {
      actes$had_fm <-
        t_had$FM |>
        filter_table_ccam(code_actes, "CCAM_COD") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM_EPMSI",
          "RHAD_NUM",
          "CCAM_COD",
          "ACV_ACT",
          "DEL_DAT_ENT",
          sup_columns
        ))) |>
        dplyr::inner_join(had_stays, by = c("ETA_NUM_EPMSI", "RHAD_NUM")) |>
        dplyr::rename(ETA_NUM = ETA_NUM_EPMSI) |>
        dplyr::mutate(
          SOURCE_ACTE = "HAD",
          TABLE_ACTE = "T_HADaaFM",
          PRIORITE_ACTE = 2L,
          CCAM_COD = substr(CCAM_COD, 1L, 7L),
          DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT)
        )
    }
  }

  list(actes = unname(actes), status = opened$status)
}


#' @description
#' Fonction extraction DCIR
#'
#' - Une prestation si acte DCIR (`DCT_ORD_NUM`, `FLX_DIS_DTD`, `FLX_EMT_NUM`,
#'  `FLX_EMT_ORD`, `FLX_EMT_TYP`, `FLX_TRT_DTD`, `ORG_CLE_NUM`, `PRS_ORD_NUM`,
#'  `REM_TYP_AFF`)
#' - `CAM_PRS_IDE` dans la table DCIR ER_CAM_F

#' Ouvre les tables PMSI d'un champ et d'une année.
#'
#' @description
#' Ouvre les tables `T_{source}{aa}{suffixe}` et pour avoir le statut
#' des tables absentes
#'
#' @param conn DBI connection
#'
#' @param source character Le champ PMSI ("MCO", "SSR", "RIP" ou "HAD").
#'
#' @param year integer de l'année des tables
#'
#' @param table_suffixes character vector suffixes des tables (ex. "A",
#' "FMSTC")
#'
#' @return list `tables` // les lazy tables nommées par suffixe (`NULL` si
#' absente)
#' `status` // un data.frame (source, year, table_name, exists)
#'
#' @keywords internal
open_pmsi_tables <- function(conn, source, year, table_suffixes) {
  formatted_year <- sprintf("%02d", year %% 100)
  table_names <- as.character(
    glue::glue("T_{source}{formatted_year}{table_suffixes}")
  )
  tables <- lapply(table_names, function(table_name) {
    tbl_oracle_if_exists(conn, table_name)
  })
  names(tables) <- table_suffixes
  tables_status <- data.frame(
    source = source,
    year = year,
    table_name = table_names,
    exists = !vapply(tables, is.null, logical(1)),
    stringsAsFactors = FALSE
  )
  list(tables = tables, status = tables_status)
}
