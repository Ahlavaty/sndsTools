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

# nolint start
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
#' @param type_extract character contenant le type de données recherché (PMSI ou
#'  DCIR), permet uniquement de ne pas avoir 2 tables avec le même nom en même temps
#'
#' @param exclude_same_sex_twins booléen pour retirer les jumeaux de même sexe
#'
#' @return lazy table de la table des patients
#'
#' @keywords internal
# nolint end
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
        last_table <- glue::glue(
          "la table {monthly_prefix} n'est pas retrouvée, arrêt table m-1"
        )
      }
    }
    print(last_table)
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

# nolint start
#' Extraction des actes CCAM PMSI
#' @description
#' Cette fonction a pour but d'extraire les
#' actes codés en CCAM dans le PMSI dont les dates `DAT_ACTE` sont
#' comprises entre `start_date` et `end_date`.
#' Pour les tables PMSI, la date est calculé par delta en date d'entrée et
#' variable `délai depuis la date d'entrée du séjour` => Renommé `DAT_ACTE`
#'
#'  La variable delta a plusieurs noms selon la source:
#' - `ENT_DAT_DEL` pour T_MCOaaA et T_RIPaaCCAM
#' - `DEL_DAT_ENT` pour T_MCOaaFMSTC, T_SSRaaFMSTC, T_MCOaaFM,
#' T_SSRaaFM, T_RIPaaFM et T_HADaaFM
#' - `SEQ_SEJ_NBJ` + `SSEQ_SEQ_NBJ` (T_HADaaB) + `DEL_DEB_SSEQ` pour T_HADaaA
#' - `CCAM_DEL_ENT_UM` pour T_SSRaaCCAM
#' La variable entrée séjour prise sera:
#' - `EXE_SOI_DTD` pour T_MCOaaC, T_SSRaaC, T_HADaaC, T_RIPaaC, T_MCOaaFASTC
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
#' Attention il peut y avoir des doublons => `filter_duplicate` = TRUE filtre
#' automatiquement les actes
#' Niveau de priorité :
#'  - MCO : A > FM > FMSTC
#'  - SSR : CCAM > FM > FMSTC
#'  - RIP : CCAM > FM
#'  - HAD : A > FM
#'
#' L'unité statistique est l'acte, la fonction extrait également les
#' informations permettant de relier les actes à:
#'
#'  - Un séjour si acte PMSI en hospitalisation (HDJ inclus)
#'  T_MCOaaFM // T_MCOaaA => (`ETA_NUM`, `RSA_NUM`) => T_MCOaaB => T_MCOaaC
#'  T_RIPaaFM => (`ETA_NUM_EPMSI`, `RIP_NUM`) => T_RIPaaRSA => T_RIPaaC
#'  T_RIPaaCCAM => (`ETA_NUM_EPMSI`, `RIP_NUM`) => T_RIPaaRSA => T_RIPaaC
#'  T_HADaaA // T_HADaaFM => (`ETA_NUM_EPMSI`, `RHAD_NUM`) => T_HADaaC
#'  T_SSRaaFM // T_SSRaaCCAM => (`ETA_NUM`, `RHA_NUM`) => T_SSRaaB => T_SSRaaC
#'
#'  - Une consultations externes si actes PMSI en consultation externes
#'  T_MCOaaFMSTC => (`ETA_NUM`, `SEQ_NUM`) => T_MCOaaFASTC
#'  T_SSRaaFMSTC => (`ETA_NUM`, `SEQ_NUM`) => T_SSRaaFASTC
#'
#' A prendre en compte:
#'  - Les actes de la tables FM et A peuvent être en doublon malgré filter_duplicate (dat_acte différent)
#'  - Les dates de certaines tables (notamment avant 2009 ne sont pas précises)
#'  -
#' @details
#' Les actes sont filtrés par préfixe sur CCAM (Classification CCAM de la CNAM)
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
#' @param ccam_source character vector. Source à extraire pour les actes dans le PMSI.
#' Valeur accepté: "MCO", "HAD", "SSR" et "RIP", Défaut c("MCO").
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
#' @param use_monthly_tables booléen pour chosir si oui ou non on traite les
#' tables mensuelles. Défaut à `TRUE`
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#' inclure dans le résultat, prises dans les tables d'actes (T_MCOaaA,
#' T_MCOaaFM, ...). Une colonne absente d'une table d'actes vaut `NULL` pour
#' les lignes de cette table. Défaut à `NULL`
#'
#'
#' @return lazy table contenant les actes CCAM, une ligne par acte. Les
#' colonnes sont les suivantes:
#' - `SOURCE_ACTE` : Source de provenance de l'acte dans le SNDS ('MCO', 'DCIR',
#' 'HAD', SSR' ou 'RIP' )
#' - `TABLE_ACTE` : Table de provenance de l'acte (ex. `T_MCOaaA`)
#' - `BEN_IDT_ANO` : Identifiant bénéficiaire anonymisé (seulement si
#'   patient_ids non `NULL` ou `recup_idt_ano` TRUE) // `NULL` si associé à un
#'    jumeaux de même sexe si `exclude_same_sex_twins` FALSE +
#'    `recup_idt_ano` TRUE
#' - `NIR_ANO_17` : NIR anonymisé (si patients_ids_filter `NULL`)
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
#' - `DGN_PAL` : Diagnostic principal (MCO/HAD)
#' - `DGN_REL` : Diagnostic relié (MCO)
#' - `GRG_GHM` : Groupe homogène de malades (MCO)
#' - `DEP_INSEE` : Code INSEE département de résidence
#' - `BDI_COD` : Code PMSI géographique de résidence
#' - `COD_SEX` : Sexe (1 = Homme, 2 = Femme, `NULL` = inconnu/erreur)
#' - `AGE_ANN` : Age en années
#' - colonnes éventuellement ajoutés par `sup_columns`
#' @examples
#' \dontrun{
#' conn <- connect_oracle()
#' extract_ccam_acte_pmsi(
#'   conn = conn,
#'   start_date = as.Date("2019-01-01"),
#'   end_date = as.Date("2019-12-31"),
#'   code_actes = c("GAQD", "HHFA016"),
#'   ccam_source = c("MCO", "SSR")
#' )
#' }
#' @export
#' @family extract
# nolint end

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
    is.logical(recup_idt_ano),
    is.logical(use_monthly_tables),
    length(ccam_source) > 0,
    all(ccam_source %in% c("MCO", "SSR", "RIP", "HAD"))
  )
  if (is.null(code_actes) && is.null(patients_ids_filter)) {
    stop(
      "Renseigner au moins un filtre : `code_actes` ou `patients_ids_filter`."
    )
  }
  stopifnot(
    is.null(code_actes) ||
      (is.character(code_actes) && all(grepl("^[A-Za-z0-9]+$", code_actes)))
  )
  patients_ids_table <- NULL
  if (!is.null(patients_ids_filter)) {
    patients_ids_table <- create_patients_ids_table(
      conn,
      patients_ids_filter,
      "PMSI",
      exclude_same_sex_twins
    )
  }
  start_year <- lubridate::year(start_date)
  end_year <- lubridate::year(end_date)
  # pour récupérer les séjours à cheval sur 2 années sauf si c'est dans le futur
  extra_year <- end_year + 1
  pmsi_years <- start_year:end_year
  if (extra_year <= lubridate::year(Sys.Date())) {
    pmsi_years <- c(pmsi_years, extra_year)
  } else {
    extra_year <- NULL
  }

  formatted_start_date <- format(start_date, "%Y-%m-%d")
  formatted_end_date <- format(end_date, "%Y-%m-%d")

  recup_idt_ano <- recup_idt_ano && is.null(patients_ids_filter)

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
    "AGE_ANN"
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
    AGE_ANN = "numeric"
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

  pmsi_results <- purrr::map(pmsi_years, function(year) {
    purrr::map(ccam_source, function(source) {
      extract_ccam_pmsi_year[[source]](
        conn = conn,
        year = year,
        code_actes,
        formatted_start_date,
        formatted_end_date,
        patients_ids_table,
        sup_columns,
        use_monthly_tables
      )
    })
  }) |>
    purrr::list_flatten()
  actes_tables <- purrr::list_flatten(purrr::map(pmsi_results, "actes"))
  if (length(actes_tables) == 0) {
    stop(
      "Aucune table d'actes disponible pour les champs et la période demandés."
    )
  }
  columns <- c(output_columns, sup_columns, "PRIORITE_ACTE")
  columns_types <- c(
    output_columns_types,
    get_columns_type(actes_tables, sup_columns)
  )
  typed_null <- list(
    character = quote(as.character(NA)),
    numeric = quote(as.numeric(NA)),
    integer = quote(as.numeric(NA)),
    Date = dbplyr::sql("CAST(NULL AS DATE)"),
    POSIXct = dbplyr::sql("CAST(NULL AS DATE)")
  )
  actes_tables <- purrr::map(actes_tables, function(table) {
    missing_columns <- setdiff(columns, colnames(table))
    null_values <- lapply(missing_columns, function(column) {
      column_type <- columns_types[column]
      if (is.na(column_type) || is.null(typed_null[[column_type]])) {
        return(NA)
      }
      typed_null[[column_type]]
    })
    names(null_values) <- missing_columns
    table |>
      dplyr::mutate(!!!null_values) |>
      dplyr::select(dplyr::all_of(columns))
  })
  start_date_sql <- dbplyr::sql(glue::glue("DATE '{formatted_start_date}'"))
  end_date_sql <- dbplyr::sql(glue::glue("DATE '{formatted_end_date}'"))
  result <-
    purrr::reduce(actes_tables, dplyr::union_all) |>
    dplyr::filter(
      DAT_ACTE >= !!start_date_sql,
      DAT_ACTE < !!end_date_sql + 1L
    )

  if (exclude_same_sex_twins && is.null(patients_ids_filter)) {
    result <- result |>
      dplyr::left_join(
        get_nir_same_sex_twins(conn),
        by = c("NIR_ANO_17" = "BEN_NIR_PSA")
      ) |>
      dplyr::filter(is.na(TOP_JUMEAUX)) |>
      dplyr::select(-TOP_JUMEAUX)
  }
  if (filter_duplicate) {
    result <- result |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(
        patient_id,
        "CCAM_COD",
        "ACV_ACT",
        "DAT_ACTE"
      )))) |>
      dbplyr::window_order(PRIORITE_ACTE) |>
      dplyr::filter(dplyr::row_number() == 1L) |>
      dplyr::ungroup()
  } else {
    result <- result |>
      dplyr::distinct()
  }
  result <- result |>
    dplyr::select(-PRIORITE_ACTE) |>
    residence_insee("PMSI")

  if (recup_idt_ano) {
    result <- result |>
      dplyr::left_join(
        retrieve_unique_idt_from_psa(conn = conn),
        by = c("NIR_ANO_17" = "BEN_NIR_PSA")
      ) |>
      dplyr::relocate(BEN_IDT_ANO, .after = NIR_ANO_17)
  }
  result
}

# nolint start
#' Extraction des actes CCAM du PMSI // MCO
#'
#' @description
#' Concerne les tables
#' T_MCOaaFM, T_MCOaaA et T_MCOaaFMSTC
#'
#' Avant 2009 il n'y a pas les variables EXE_SOI_DTD et EXE_SOI_DTF dans les tables C du PMSI MCO
#' Pour la date de sortie il n'y a que la variable SOR_ANN/SOR_MOI
#' Pour permettre une extraction avant 2009 des choix ont été fait et peuvent rendre les dates imprécises:
#'  - EXE_SOI_DTD approximé par le premier jour du mois de sortie
#'  - EXE_SOI_DTF approximé par le dernier jour du mois de sortie
#'
#' Les données de date avant 2009 doivent être utilisé avec prudence (utile pour vérifier des antécédents
#' ou exclure des patients prévalents) pas pour inférer une date index
#'
#' Certaines tables ne sont pas utilisées certaines années pour cause de variable absente:
#' -- DELAI ACTE :
#'  - T_MCOaaFM et FMSTC avant 2013
#'  - T_MCOaaCSTC en 2008
#' -- AGE :
#'  - FASTC avant 2013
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
    "MCO",
    year,
    c("B", "C", "A", "FM", "CSTC", "FMSTC", "FASTC"),
    use_monthly_tables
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
        AGE_ANN
      ) |>
      dplyr::distinct()
    if (year < 2009) {
      mco_stays_c <-
        t_mco$C |>
        filter_pmsi_quality("MCO", "C", year) |>
        dplyr::mutate(
          EXE_SOI_DTD = TO_DATE(
            paste0(SOR_ANN, "-", SOR_MOI, "-01"),
            "YYYY-MM-DD"
          ),
          EXE_SOI_DTF = LAST_DAY(EXE_SOI_DTD)
        )
    } else {
      mco_stays_c <-
        t_mco$C |>
        filter_pmsi_quality("MCO", "C", year)
    }
    mco_stays <-
      mco_stays_c |>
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

  if (!is.null(t_mco$A) && !is.null(t_mco$B) && !is.null(t_mco$C)) {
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

  if (
    !is.null(t_mco$FM) && !is.null(t_mco$B) && !is.null(t_mco$C) && year >= 2013
  ) {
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
  if (!is.null(t_mco$CSTC) && !is.null(t_mco$FMSTC) && year >= 2013) {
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
              dplyr::any_of(c("AGE_ANN", "COD_SEX", "BDI_DEP", "BDI_COD"))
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
  # ignore l'absence de FASTC
  list(
    actes = unname(actes),
    status = opened$status[!grepl("FASTC$", opened$status$table_name), ]
  )
}

# nolint start
#' Extraction des actes CCAM du PMSI // SSR
#'
#' Avant 2009 il n'y a pas les variables EXE_SOI_DTD et EXE_SOI_DTF dans les tables C du PMSI SSR
#' Pour la date de sortie il n'y a que la variable SOR_ANN/SOR_MOI
#' Pour permettre une extraction avant 2009 des choix ont été fait et peuvent rendre les dates imprécises:
#'  - EXE_SOI_DTD approximé par le premier jour du mois de sortie
#'  - EXE_SOI_DTF approximé par le dernier jour du mois de sortie
#'
#' Les données de date avant 2009 doivent être utilisé avec prudence (utile pour vérifier des antécédents
#' ou exclure des patients prévalents) pas pour inférer une date index
#'
#' Certaines tables ne sont pas utilisées certaines années pour cause de variable absente:
#' -- DELAI ACTE :
#'  - T_SSRaaB et CCAM avant 2010
#'  - T_SSRaaFM avant 2012
#' -- AGE :
#'  - FASTC avant 2013
#'
#' T_RIPaaCCAM n'existe qu'à partir de 2009
#'
#' @description
#' Concerne les tables T_SSRaaCCAM, T_SSRaaFM et T_SSRaaFMSTC
#' T_SSRaaA uniquement avant 2009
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
  # A table acte avant 2009
  if (
    year < 2009 &&
      !is.null(t_ssr$A) &&
      !is.null(t_ssr$B) &&
      !is.null(t_ssr$C)
  ) {
    ssr_stays_2008 <-
      t_ssr$C |>
      filter_pmsi_quality("SSR", "C", year) |>
      dplyr::select(ETA_NUM, RHA_NUM, NIR_ANO_17) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()
    ssr_rhs_2008 <-
      t_ssr$B |>
      filter_pmsi_quality("SSR", "B", year) |>
      dplyr::select(
        ETA_NUM,
        RHA_NUM,
        RHS_NUM,
        MOI_ANN,
        AGE_ANN,
        COD_SEX,
        BDI_DEP,
        BDI_COD
      ) |>
      dplyr::distinct() |>
      dplyr::mutate(
        EXE_SOI_DTD = TO_DATE(paste0("01", MOI_ANN), "DDMMYYYY"),
        EXE_SOI_DTF = LAST_DAY(EXE_SOI_DTD)
      ) |>
      dplyr::select(-MOI_ANN)
    actes$ssr_a <-
      t_ssr$A |>
      filter_table_ccam(code_actes, "CDC_ACT") |>
      dplyr::select(dplyr::any_of(c(
        "ETA_NUM",
        "RHA_NUM",
        "RHS_NUM",
        "CDC_ACT",
        sup_columns
      ))) |>
      dplyr::inner_join(
        ssr_rhs_2008,
        by = c("ETA_NUM", "RHA_NUM", "RHS_NUM")
      ) |>
      dplyr::inner_join(ssr_stays_2008, by = c("ETA_NUM", "RHA_NUM")) |>
      dplyr::mutate(
        SOURCE_ACTE = "SSR",
        TABLE_ACTE = "T_SSRaaA",
        PRIORITE_ACTE = 1L,
        CCAM_COD = substr(CDC_ACT, 1L, 7L),
        DAT_ACTE = EXE_SOI_DTD
      )
  }
  # table C (Date des séjours)
  if (year >= 2009 && !is.null(t_ssr$C)) {
    ssr_stays <-
      t_ssr$C |>
      filter_pmsi_quality("SSR", "C", year) |>
      dplyr::filter(dbplyr::sql(exe_soi_dtd_condition)) |>
      dplyr::select(ETA_NUM, RHA_NUM, NIR_ANO_17, EXE_SOI_DTD, EXE_SOI_DTF) |>
      filter_pmsi_patients(patients_ids_table) |>
      dplyr::distinct()

    # table B (Séjour)
    if (year >= 2010 && !is.null(t_ssr$B)) {
      ssr_rhs <-
        t_ssr$B |>
        filter_pmsi_quality("SSR", "B", year) |>
        dplyr::select(
          ETA_NUM,
          RHA_NUM,
          RHS_NUM,
          RHS_ANT_SEJ_ENT,
          SEJ_ANT,
          AGE_ANN,
          COD_SEX,
          BDI_DEP,
          BDI_COD
        ) |>
        dplyr::distinct()

      ssr_stays_b <- ssr_rhs |>
        dplyr::group_by(ETA_NUM, RHA_NUM) |>
        dbplyr::window_order(RHS_ANT_SEJ_ENT) |>
        dplyr::filter(dplyr::row_number() == 1L) |>
        dplyr::ungroup() |>
        dplyr::select(ETA_NUM, RHA_NUM, AGE_ANN, COD_SEX, BDI_DEP, BDI_COD)
    }
    # table CCAM ( actes CCAM)
    if (year >= 2010 && !is.null(t_ssr$CCAM) && !is.null(t_ssr$B)) {
      ssr_ccam <-
        t_ssr$CCAM |>
        filter_table_ccam(code_actes, "CCAM_ACT") |>
        dplyr::select(dplyr::any_of(c(
          "ETA_NUM",
          "RHA_NUM",
          "RHS_NUM",
          "CCAM_ACT",
          "CCAM_COD_ACT",
          "CCAM_DEL_ENT_UM",
          "DEL_DAT_ENT",
          sup_columns
        ))) |>
        dplyr::inner_join(ssr_rhs, by = c("ETA_NUM", "RHA_NUM", "RHS_NUM")) |>
        dplyr::inner_join(ssr_stays, by = c("ETA_NUM", "RHA_NUM")) |>
        dplyr::mutate(
          SOURCE_ACTE = "SSR",
          TABLE_ACTE = "T_SSRaaCCAM",
          PRIORITE_ACTE = 1L,
          CCAM_COD = substr(CCAM_ACT, 1L, 7L),
          ACV_ACT = CCAM_COD_ACT
        )
      if (year >= 2020) {
        ssr_ccam <- ssr_ccam |>
          dplyr::mutate(DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT))
      } else {
        # jusqu'en 2019 : CCAM_DEL_ENT_UM compte depuis l'entrée dans l'UM,
        # ramené à l'entrée du séjour avec RHS_ANT_SEJ_ENT et SEJ_ANT
        ssr_ccam <- ssr_ccam |>
          dplyr::mutate(
            DAT_ACTE = EXE_SOI_DTD +
              as.integer(RHS_ANT_SEJ_ENT) -
              as.integer(SEJ_ANT) +
              as.integer(CCAM_DEL_ENT_UM)
          )
      }
      actes$ssr_ccam <- ssr_ccam
    }

    # FM  (fichier facturation pmsi actes CCAM)
    if (year >= 2012 && !is.null(t_ssr$FM)) {
      ssr_fm_stays <- ssr_stays
      if (!is.null(t_ssr$B)) {
        ssr_fm_stays <- ssr_fm_stays |>
          dplyr::left_join(ssr_stays_b, by = c("ETA_NUM", "RHA_NUM"))
      }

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
        dplyr::inner_join(ssr_fm_stays, by = c("ETA_NUM", "RHA_NUM")) |>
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
  if (year >= 2013 && !is.null(t_ssr$CSTC) && !is.null(t_ssr$FMSTC)) {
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
              dplyr::any_of(c("AGE_ANN", "COD_SEX", "BDI_DEP", "BDI_COD"))
            ) |>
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

  # ignore l'absence de FASTC
  list(
    actes = unname(actes),
    status = opened$status[!grepl("FASTC$", opened$status$table_name), ]
  )
}

# nolint start
#' Extraction des actes CCAM du PMSI // RIM-P (psychiatrie)
#'
#' Utilisable qu'à partir de 2013
#'
#' Certaines tables ne sont pas utilisées certaines années pour cause de variable absente:
#' -- DELAI ACTE :
#'  - T_RIPaaFM avant 2013
#'
#' T_RIPaaCCAM n'existe qu'à partir de 2017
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
    c("C", "CCAM", "FM", "RSA"),
    use_monthly_tables
  )
  t_rip <- opened$tables
  actes <- list()

  # C (Date des séjours)
  if (year >= 2009 && !is.null(t_rip$C)) {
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

    # RSA (résumé séjour, récupération données démo patients)
    if (!is.null(t_rip$RSA)) {
      rip_rsa <- t_rip$RSA |>
        filter_pmsi_quality("RIP", "RSA", year)
      if (year >= 2010) {
        rip_rsa <- rip_rsa |>
          dplyr::rename(DEL_DAT = ENT_DEL_DAT)
      }
      rip_stays_rsa <- rip_rsa |>
        dplyr::select(
          ETA_NUM_EPMSI,
          RIP_NUM,
          DEL_DAT,
          AGE_ANN,
          COD_SEX,
          BDI_DEP,
          BDI_COD
        ) |>
        dplyr::group_by(ETA_NUM_EPMSI, RIP_NUM) |>
        dbplyr::window_order(DEL_DAT) |>
        dplyr::filter(dplyr::row_number() == 1L) |>
        dplyr::ungroup() |>
        dplyr::select(-DEL_DAT)
      rip_stays <- rip_stays |>
        dplyr::inner_join(rip_stays_rsa, by = c("ETA_NUM_EPMSI", "RIP_NUM"))
    }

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
    if (year >= 2013 && !is.null(t_rip$FM)) {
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

  # ignore l'absence de RSA
  list(
    actes = unname(actes),
    status = opened$status[!grepl("RSA$", opened$status$table_name), ]
  )
}


# nolint start
#' Extraction des actes CCAM du PMSI // HAD
#'
#' Utilisable qu'à partir de 2010
#'
#' Certaines tables ne sont pas utilisées certaines années pour cause de variable absente:
#' -- DELAI ACTE :
#'  - T_HADaaFM avant 2013
#'
#' T_HADaaA n'existe qu'à partir de 2010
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
    c("B", "C", "A", "FM", "GRP"),
    use_monthly_tables
  )
  t_had <- opened$tables
  actes <- list()
  # C (Date des séjours)
  if (year >= 2009 && !is.null(t_had$C)) {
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

    # table B (séjour)
    if (year >= 2010 && !is.null(t_had$B)) {
      had_sub_sequences <-
        t_had$B |>
        dplyr::select(
          ETA_NUM_EPMSI,
          RHAD_NUM,
          SEQ_NUM,
          SSEQ_NUM,
          SEQ_SEJ_NBJ,
          SSEQ_SEQ_NBJ,
          dplyr::any_of(c(
            DGN_PAL,
            AGE_ANN,
            COD_SEX,
            BDI_DEP,
            BDI_COD
          ))
        ) |>
        dplyr::distinct()
      # GRP (table GHT et des GHPC (groupage paprica))
      if (!is.null(t_had$GRP)) {
        had_sub_sequences <- had_sub_sequences |>
          dplyr::anti_join(
            t_had$GRP |>
              dplyr::filter(GHT_NUM == "99") |>
              dplyr::select(ETA_NUM_EPMSI, RHAD_NUM, SEQ_NUM, SSEQ_NUM) |>
              dplyr::distinct(),
            by = c("ETA_NUM_EPMSI", "RHAD_NUM", "SEQ_NUM", "SSEQ_NUM")
          )
      }
      had_stays_b <- had_sub_sequences |>
        dplyr::group_by(ETA_NUM_EPMSI, RHAD_NUM) |>
        dbplyr::window_order(SEQ_SEJ_NBJ, SSEQ_SEQ_NBJ) |>
        dplyr::filter(dplyr::row_number() == 1L) |>
        dplyr::ungroup() |>
        dplyr::select(
          ETA_NUM_EPMSI,
          RHAD_NUM,
          dplyr::any_of(c(
            DGN_PAL,
            AGE_ANN,
            COD_SEX,
            BDI_DEP,
            BDI_COD
          ))
        )
      # A (tables actes)
      if (!is.null(t_had$A)) {
        had_a <-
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
            ACV_ACT = ACT_COD
          )
        if (year >= 2020) {
          had_a <- had_a |>
            dplyr::mutate(DAT_ACTE = EXE_SOI_DTD + as.integer(DEL_DAT_ENT))
        } else {
          had_a <- had_a |>
            dplyr::mutate(
              DAT_ACTE = EXE_SOI_DTD +
                as.integer(SEQ_SEJ_NBJ) +
                as.integer(SSEQ_SEQ_NBJ) +
                as.integer(DEL_DEB_SSEQ)
            )
        }
        actes$had_a <- had_a
      }
    }

    # FM (fichier facturation pmsi actes CCAM)
    if (year >= 2013 && !is.null(t_had$FM)) {
      had_fm_stays <- had_stays
      if (!is.null(t_had$B)) {
        had_fm_stays <- had_fm_stays |>
          dplyr::left_join(had_stays_b, by = c("ETA_NUM_EPMSI", "RHAD_NUM"))
      }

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
        dplyr::inner_join(had_fm_stays, by = c("ETA_NUM_EPMSI", "RHAD_NUM")) |>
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
  # ignore l'absence de GRP
  list(
    actes = unname(actes),
    status = opened$status[!grepl("GRP$", opened$status$table_name), ]
  )
}

# nolint start
#' Extraction des actes CCAM DCIR
#' @description
#' Cette fonction a pour but d'extraire les actes codés en CCAM dans le DCIR
#' dont les dates `DAT_ACTE` sont comprises entre `start_date` et `end_date`.
#'
#' L'unité statistique est l'acte. La fonction extrait les clés de la
#' prestation (`DCT_ORD_NUM`, `FLX_DIS_DTD`, `FLX_EMT_NUM`, `FLX_EMT_ORD`,
#' `FLX_EMT_TYP`, `FLX_TRT_DTD`, `ORG_CLE_NUM`, `PRS_ORD_NUM`,
#' `REM_TYP_AFF`) => ER_PRS_F, ainsi que des informations sur :
#'  - le bénéficiaire
#'  - les professionnels de santé
#'
#'  - le lieu de l'acte:
#' il n'y a pas de variable de commune ou de département du lieu de l'acte dans le DCIR
#' Les éléments disponibles sont :
#'  - `EXE_LIE_COD` type de lieu (cabinet, domicile,
#'   établissement)
#'  - `PFS_EXE_NUM` Ses 2 premiers caractères sont le département d'implantation du cabinet (
#' commune dans le référentiel DA_PRA_R)
#' la commune du cabinet est dans le référentiel DA_PRA_R (`PFS_EXC_COM`, `PFS_COD_POS`,
#'   jointure `PFS_PFS_NUM` = `PFS_EXE_NUM`) ==> Non implémenté, à voir si utile
#' - `ETB_EXE_FIN` FINESS de l'établissement exécutant si disponible
#'
#'
#' @details
#' Les actes sont filtrés par préfixe sur `CAM_PRS_IDE`
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param start_date Date début de la période sur laquelle extraire les actes
#'
#' @param end_date Date fin de la période sur laquelle extraire les actes
#'
#' @param code_actes character vector (Optionnel). Les codes des actes à
#' extraire, par préfixe. Défaut à `NULL`
#' Obligatoire si `patients_ids_filter` n'est pas fourni.
#'
#' @param filter_duplicate booléen pour supprimer les lignes dupliquées
#' (même patient, code, activité et date). Défaut à `TRUE`
#'
#' @param patients_ids_filter data.frame (Optionnel). Un data.frame contenant
#'   les paires d'identifiants des patients pour lesquels les délivrances de
#'   médicaments doivent être extraites. Les colonnes de ce data.frame doivent
#'   être "BEN_IDT_ANO" et "BEN_NIR_PSA". Les "BEN_NIR_PSA" doivent être tous
#'   les "BEN_NIR_PSA" associés aux "BEN_IDT_ANO" fournis. Défaut à NULL.
#'
#' @param dis_dtd_lag_months Integer (Optionnel). Le nombre maximum de mois de
#' décalage de `FLX_DIS_DTD` par rapport à `EXE_SOI_DTD`. Défaut à 6 mois.
#'
#' @param exclude_same_sex_twins booléen pour exclure les jumeaux de même sexe.
#' Défaut à `FALSE`
#'
#' @param exclude_pmsi booléen pour exclure les actes présents dans le PMSI
#' Défaut à `TRUE`
#'
#' @param recup_idt_ano booléen pour ajouter `BEN_IDT_ANO` quand
#' `patients_ids_filter` n'est pas fourni : pris dans IR_BEN_R (ou
#' IR_BEN_R_ARC si absent d'IR_BEN_R) par `BEN_NIR_PSA` et `BEN_RNG_GEM`, cf.
#' [retrieve_unique_idt_from_psa()]. Défaut à `FALSE`
#'
#' @param sup_columns character vector (Optionnel). Colonnes supplémentaires à
#' inclure dans le résultat, prises dans ER_PRS_F ou ER_CAM_F. Défaut à `NULL`.
#'
#' @return lazy table contenant les actes CCAM du DCIR, une ligne par acte.
#' Les colonnes sont les suivantes:
#' - `SOURCE_ACTE` : 'DCIR'
#' - `TABLE_ACTE` : 'ER_CAM_F'
#' - `BEN_NIR_PSA` : Pseudo-NIR du bénéficiaire (seulement si
#'   `patients_ids_filter` est nul)
#' - `BEN_RNG_GEM` : Rang gémellaire (seulement si `patients_ids_filter` est
#'   nul)
#' - `BEN_IDT_ANO` : Identifiant bénéficiaire anonymisé (si
#'   `patients_ids_filter` non nul ou `recup_idt_ano` = TRUE)
#' - `CCAM_COD` : Code CCAM de l'acte (7 caractères)
#' - `ACV_ACT` : Code de l'activité de l'acte
#' - `DAT_ACTE` : Date de l'acte (`EXE_SOI_DTD`)
#' - `EXE_SOI_DTD` : Date de début des soins
#' - `EXE_SOI_DTF` : Date de fin des soins
#' - `DCT_ORD_NUM`, `FLX_DIS_DTD`, `FLX_EMT_ORD`, `FLX_EMT_NUM`,
#'   `FLX_EMT_TYP`, `FLX_TRT_DTD`, `ORG_CLE_NUM`, `PRS_ORD_NUM`,
#'   `REM_TYP_AFF` : Clés de jointure avec ER_PRS_F
#' - `BEN_RES_COM` : Commune de résidence (libellé de la documentation :
#'   "commune de résidence du destinataire du règlement")
#' - `BEN_RES_DPT` : Département de résidence du bénéficiaire
#' - `PSP_PPS_NUM` : N° RPPS du prescripteur salarié
#' - `ETB_PRE_FIN` : N° FINESS de l'établissement prescripteur
#' - `PFS_EXE_NUM` : N° du professionnel de santé exécutant
#' - `PFS_PRE_NUM` : N° du professionnel de santé prescripteur
#' - `PRS_PRE_MTT` : Code origine de la prescription
#' - `PSE_ACT_NAT` : Nature d'activité du PS exécutant
#' - `PSE_SPE_COD` : Spécialité médicale du PS exécutant
#' - `PSP_SPE_COD` : Spécialité médicale du PS prescripteur
#' - `EXE_LIE_COD` : Lieu d'exécution de l'acte (type de lieu)
#' - `COD_SEX` : Sexe (1 = Homme, 2 = Femme, `NULL` = inconnu/erreur) (depuis `BEN_SEX_COD` dans le DCIR)
#' - `BEN_NAI_ANN` : Année de naissance du bénéficiaire ('1600' = valeur de
#'   remplacement si inconnue)
#' - `AGE_ANN` : Age en années (calculé par `EXE_SOI_DTD` - `BEN_NAI_ANN` // `NULL` si année inconnue = '1600')
#' - `DEP_INSEE` : Code INSEE département de résidence
#' - `COM_INSEE`: Code INSEE commune de résidence
#' - `ETB_EXE_FIN` : N° FINESS de l'établissement exécutant (ER_ETE_F)
#' - les colonnes de `sup_columns`
#'
#' @examples
#' \dontrun{
#' conn <- connect_oracle()
#' extract_ccam_acte_dcir(
#'   conn = conn,
#'   start_date = as.Date("2019-01-01"),
#'   end_date = as.Date("2019-12-31"),
#'   code_actes = c("GAQD", "HHFA016")
#' )
#' }
#' @export
#' @family extract
# nolint end
extract_ccam_acte_dcir <- function(
  conn,
  start_date,
  end_date,
  code_actes = NULL,
  filter_duplicate = TRUE,
  patients_ids_filter = NULL,
  exclude_same_sex_twins = FALSE,
  exclude_pmsi = TRUE,
  recup_idt_ano = TRUE,
  dis_dtd_lag_months = 6,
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
    is.logical(exclude_pmsi),
    is.logical(recup_idt_ano)
  )
  if (is.null(code_actes) && is.null(patients_ids_filter)) {
    stop(
      "Renseigner au moins un filtre : `code_actes` ou `patients_ids_filter`."
    )
  }
  stopifnot(
    is.null(code_actes) ||
      (is.character(code_actes) && all(grepl("^[A-Za-z0-9]+$", code_actes)))
  )
  patients_ids_table <- NULL
  if (!is.null(patients_ids_filter)) {
    patients_ids_table <- create_patients_ids_table(
      conn,
      patients_ids_filter,
      "DCIR",
      exclude_same_sex_twins
    )
  }
  if (!is.null(code_actes)) {
    print(
      glue::glue(
        "Extracting CCAM acts starting with {paste(code_actes, collapse = ' or ')} from DCIR" # nolint
      )
    )
  } else {
    print(glue::glue(
      "Extracting all CCAM acts from DCIR for patients_ids_filter"
    ))
  }

  if (is.null(patients_ids_filter)) {
    patient_columns <- c("BEN_NIR_PSA", "BEN_RNG_GEM")
  } else {
    patient_columns <- "BEN_IDT_ANO"
  }
  output_columns <- c(
    "SOURCE_ACTE",
    "TABLE_ACTE",
    patient_columns,
    "CCAM_COD",
    "ACV_ACT",
    "DAT_ACTE",
    "EXE_SOI_DTD",
    "EXE_SOI_DTF",
    "COD_SEX",
    "AGE_ANN",
    "DEP_INSEE",
    "COM_INSEE",
    COLS_DCIR_JOIN_KEY
  )
  ben_columns <- c(
    "BEN_SEX_COD",
    "BEN_NAI_ANN",
    "BEN_RES_DPT",
    "BEN_RES_COM"
  )

  prs_columns <- c(
    "PSP_PPS_NUM",
    "ETB_PRE_FIN",
    "PFS_EXE_NUM",
    "PFS_PRE_NUM",
    "PRS_PRE_MTT",
    "PSE_ACT_NAT",
    "PSE_SPE_COD",
    "PSP_SPE_COD",
    "EXE_LIE_COD"
  )
  sup_columns <- setdiff(
    sup_columns,
    c(
      output_columns,
      prs_columns,
      "ETB_EXE_FIN",
      "BEN_NIR_PSA",
      "BEN_RNG_GEM",
      "BEN_IDT_ANO",
      "TOP_JUMEAUX"
    )
  )
  if (length(sup_columns) == 0) {
    sup_columns <- NULL
  }

  # TODO : Extract as a utils (cf. extract_drugs_erphaf).
  dis_dtd_end_date <-
    end_date |>
    lubridate::add_with_rollback(
      lubridate::period(dis_dtd_lag_months, units = "months")
    ) |>
    lubridate::floor_date("months")

  start_year <- lubridate::year(start_date)
  end_year <- lubridate::year(dis_dtd_end_date)

  formatted_start_date <- format(start_date, "%Y-%m-%d")
  formatted_end_date <- format(end_date, "%Y-%m-%d")
  formatted_dis_dtd_end_date <- format(dis_dtd_end_date, "%Y-%m-%d")

  first_non_archived_year <- get_first_non_archived_year(conn)
  # For archived years, flx distrib for exec in dec. in year Y are in jan/feb of year Y+1 cf. https://github.com/SNDStoolers/sndsTools/issues/82 # nolint
  # J'ai ajouté sous forme de fonction la concaténation des tables archivées # nolint
  # la fonction est dans utils.R
  # TODO: we need to add a test for this special case.
  if (start_year < first_non_archived_year) {
    dis_dtd_end_date <- max(
      dis_dtd_end_date,
      end_date |>
        lubridate::add_with_rollback(
          lubridate::period(dis_dtd_lag_months + 2, units = "months")
        ) |>
        lubridate::floor_date("months")
    )
  }

  er_prs_f <- tbl_dcir_with_archives(
    conn,
    "ER_PRS_F",
    start_year,
    end_year,
    first_non_archived_year,
    columns = c(
      COLS_DCIR_JOIN_KEY,
      "BEN_NIR_PSA",
      "BEN_RNG_GEM",
      "EXE_SOI_DTD",
      "EXE_SOI_DTF",
      "DPN_QLF",
      "PRS_DPN_QLP",
      ben_columns,
      prs_columns,
      sup_columns
    ) |>
      unique()
  )
  missing_prs_columns <- setdiff(prs_columns, colnames(er_prs_f))
  if (length(missing_prs_columns) > 0) {
    print(glue::glue(
      "Colonnes absentes de ER_PRS_F (non extraites) : ",
      "{paste(missing_prs_columns, collapse = ', ')}"
    ))
  }
  er_cam_f <- tbl_dcir_with_archives(
    conn,
    "ER_CAM_F",
    start_year,
    end_year,
    first_non_archived_year,
    columns = c(
      COLS_DCIR_JOIN_KEY,
      "CAM_PRS_IDE",
      "CAM_ACT_COD",
      setdiff(sup_columns, colnames(er_prs_f))
    )
  )
  er_ete_f <- tbl_dcir_with_archives(
    conn,
    "ER_ETE_F",
    start_year,
    end_year,
    first_non_archived_year,
    columns = c(COLS_DCIR_JOIN_KEY, "ETE_IND_TAA", "ETB_EXE_FIN")
  )

  # Flux date filters (FLX_DIS_DTD is an index in DCIR tables)
  dis_dtd_condition <- glue::glue(
    "FLX_DIS_DTD >= DATE '{formatted_start_date}' AND FLX_DIS_DTD <= DATE '{formatted_dis_dtd_end_date}'" # nolint
  )
  soi_dtd_condition <- glue::glue(
    "EXE_SOI_DTD >= DATE '{formatted_start_date}' AND EXE_SOI_DTD <= DATE '{formatted_end_date}'" # nolint
  )

  er_prs_f_clean <- er_prs_f |>
    dplyr::filter(
      dbplyr::sql(dis_dtd_condition),
      dbplyr::sql(soi_dtd_condition)
    ) |>
    dplyr::filter(
      (DPN_QLF != 71 | is.na(DPN_QLF)),
      (PRS_DPN_QLP != 71 | is.na(PRS_DPN_QLP))
    ) |>
    dplyr::select(
      -dplyr::any_of(
        setdiff(c("DPN_QLF", "PRS_DPN_QLP"), sup_columns)
      )
    )

  er_cam_f_filtered <- er_cam_f |>
    dplyr::filter(dbplyr::sql(dis_dtd_condition)) |>
    filter_table_ccam(code_actes, "CAM_PRS_IDE")

  er_ete_f_filtered <- er_ete_f |>
    dplyr::filter(dbplyr::sql(dis_dtd_condition))

  # Activité des établissements en T2A, déjà comptée dans le PMSI
  er_ete_f_taa <- er_ete_f_filtered |>
    dplyr::filter(ETE_IND_TAA == 1L) |>
    dplyr::select(dplyr::all_of(COLS_DCIR_JOIN_KEY)) |>
    dplyr::distinct()

  # FINESS de l'établissement exécutant (actes réalisés en établissement)
  er_ete_f_finess <- er_ete_f_filtered |>
    dplyr::group_by(dplyr::across(dplyr::all_of(COLS_DCIR_JOIN_KEY))) |>
    dplyr::summarise(
      ETB_EXE_FIN = min(ETB_EXE_FIN, na.rm = TRUE),
      .groups = "drop"
    )

  query <- er_prs_f_clean |>
    dplyr::inner_join(er_cam_f_filtered, by = COLS_DCIR_JOIN_KEY)

  if (exclude_pmsi) {
    query <- query |>
      dplyr::anti_join(er_ete_f_taa, by = COLS_DCIR_JOIN_KEY)
  }

  query <- query |>
    dplyr::left_join(er_ete_f_finess, by = COLS_DCIR_JOIN_KEY) |>
    dplyr::mutate(
      SOURCE_ACTE = "DCIR",
      TABLE_ACTE = "ER_CAM_F",
      CCAM_COD = substr(CAM_PRS_IDE, 1L, 7L),
      ACV_ACT = CAM_ACT_COD,
      DAT_ACTE = EXE_SOI_DTD,
      AGE_ANN = dplyr::case_when(
        is.na(BEN_NAI_ANN) | BEN_NAI_ANN == "1600" ~ NA_real_,
        TRUE ~ as.numeric(year(EXE_SOI_DTD) - as.integer(BEN_NAI_ANN))
      ),
      COD_SEX = dplyr::case_when(
        BEN_SEX_COD == 1 ~ "1",
        BEN_SEX_COD == 2 ~ "2",
        TRUE ~ NA_character_
      )
    ) |>
    residence_insee("DCIR")

  if (!is.null(patients_ids_table)) {
    patients_ids_dcir <- patients_ids_table |>
      dplyr::select(dplyr::any_of(c(
        "BEN_IDT_ANO",
        "BEN_NIR_PSA",
        "BEN_RNG_GEM"
      ))) |>
      dplyr::distinct()
    patients_join_keys <- intersect(
      c("BEN_NIR_PSA", "BEN_RNG_GEM"),
      colnames(patients_ids_dcir)
    )
    query <- query |>
      dplyr::inner_join(patients_ids_dcir, by = patients_join_keys)
  }
  if (exclude_same_sex_twins) {
    query <- query |>
      dplyr::left_join(get_nir_same_sex_twins(conn), by = "BEN_NIR_PSA") |>
      dplyr::filter(is.na(TOP_JUMEAUX)) |>
      dplyr::select(-TOP_JUMEAUX)
  }

  if (filter_duplicate) {
    query <- query |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(
        patient_columns,
        "CCAM_COD",
        "ACV_ACT",
        "DAT_ACTE"
      )))) |>
      dbplyr::window_order(FLX_DIS_DTD, DCT_ORD_NUM) |>
      dplyr::filter(dplyr::row_number() == 1L) |>
      dplyr::ungroup()
  } else {
    query <- query |>
      dplyr::distinct()
  }

  query <- query |>
    dplyr::select(
      dplyr::all_of(output_columns),
      dplyr::any_of(c(prs_columns, "ETB_EXE_FIN", sup_columns))
    )

  # BEN_IDT_ANO à partir du pseudo-NIR et du rang gémellaire
  # (inutile avec filtre patients)
  if (recup_idt_ano && is.null(patients_ids_filter)) {
    query <- query |>
      dplyr::left_join(
        retrieve_unique_idt_from_psa(use_rng_gem = TRUE, conn = conn),
        by = c("BEN_NIR_PSA", "BEN_RNG_GEM")
      ) |>
      dplyr::relocate(BEN_IDT_ANO, .after = BEN_RNG_GEM)
  }

  query
}
