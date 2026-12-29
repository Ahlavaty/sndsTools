#' onLoad function
#' @description
#' Cette fonction est appelée lors du chargement du package ou d'une de ses
#' fonctions (via `::`). Elle configure le fuseau horaire par défaut à
#' "Europe/Paris" pour :
#' - `TZ`: la session R
#' - `ORA_SDTZ`: les connexions Oracle, pour s'assurer que les datetimes sont
#'   traitées dans le bon fuseau horaire.
#' Cette configuration est essentielle pour garantir la cohérence entre les
#' objets datetime manipulés dans R et ceux stockés ou récupérés depuis la base
#' de données Oracle : [cf détails et exemples](https://soeiro.gitlab.io/pepidoc/r.html#dates-heures-et-fuseaux-horaires). # nolint
#' @return NULL
#' @export
#' @family utils
.onLoad <- function(libname, pkgname) {
  Sys.setenv(
    TZ = "Europe/Paris",
    ORA_SDTZ = "Europe/Paris"
  )
  logger::log_info(
    "Charge le package sndsTools.
    Variables d'environment TZ et ORA_SDTZ fixées à 'Europe/Paris.'"
  )
}
# run if the code is run on the portal
if (dir.exists("~/sasdata1")) {
  .onLoad()
}

#' Initialisation de la connexion à la base de données.
#'
#' @return dbConnection Connexion à la base de données oracle
#'
#' @export
#' @family utils
connect_oracle <- function() {
  require(ROracle)
  drv <- DBI::dbDriver("Oracle")
  conn <- DBI::dbConnect(drv, dbname = "IPIAMPR2.WORLD")
  conn
}

#' Récupération du profil SNDS de l'utilisateur connecté.
#' @description
#' Sur le portail, chaque utilisateur appartient à un profil (`PROFIL_XXX`)
#' qui est le schéma hébergeant les tables du SNDS. Le nom du profil est
#' déduit de l'identifiant Système. C'est plus rapide qu'une [récupération via
#' Oracle](https://soeiro.gitlab.io/pepidoc/oracle.html#profil-de-connexion).
#' @return Nom du schéma du profil.
#'
#' @export
#' @family utils
get_profile_from_env <- function() {
  user <- Sys.getenv("USER")
  num <- substr(user, 11, 13)
  paste0("PROFIL_", num)
}

#' Accès à une table du SNDS en qualifiant le schéma du profil.
#' @description
#' Les connexions Oracle du portail nécessitent de déclarer le schéma du profil
#' Hors Oracle, elle se rabat sur [dplyr::tbl()].
#' @param conn Connexion à la base de données
#' @param table_name Nom de la table
#' @param profil Nom du schéma du profil. Par défaut, celui de l'utilisateur
#' connecté.
#' @return Table lazy
#'
#' @export
#' @family utils
tbl_oracle <- function(conn, table_name, profil = NULL) {
  # fonctionnement en duckdb ou autre DBI, sans schéma
  if (!inherits(conn, "OraConnection")) {
    return(dplyr::tbl(conn, table_name))
  }
  if (is.null(profil)) {
    profil <- get_profile_from_env()
  }
  dplyr::tbl(conn, DBI::Id(schema = profil, table = table_name))
}

#' Création d'une table à partir d'une requête SQL.
#' @details
#' La fonction crée une table sous Oracle à partir d'une requête SQL.
#' Si la table `output_table_name` existe déjà, elle est écrasée si
#' le paramètre `overwrite` est TRUE.
#' @param conn Connexion à la base de données
#' @param output_table_name Nom de la table de sortie
#' @param query Requête SQL
#' @param overwrite Logical. Indique si la table `output_table_name`
#' doit être écrasée dans le cas où elle existe déjà. Défaut à FALSE.
#' @return NULL
#'
#' @export
#' @family utils
create_table_from_query <- function(
  conn = NULL,
  output_table_name = NULL,
  query = NULL,
  overwrite = FALSE
) {
  stopifnot(
    !DBI::dbExistsTable(conn, output_table_name) ||
      (DBI::dbExistsTable(conn, output_table_name) && overwrite)
  )
  if (DBI::dbExistsTable(conn, output_table_name) && overwrite) {
    DBI::dbRemoveTable(conn, output_table_name)
  }
  query <- dbplyr::sql_render(query)
  DBI::dbExecute(
    conn,
    glue::glue(
      "CREATE TABLE {output_table_name} AS {query}"
    )
  )
}

#' Insertion des résultats d'une requête SQL dans une table existante.
#' @param conn Connexion à la base de données
#' @param output_table_name Nom de la table de sortie
#' @param query Requête SQL
#' @return NULL
#'
#' @export
#' @family utils
insert_into_table_from_query <- function(
  conn = NULL,
  output_table_name = NULL,
  query = NULL
) {
  stopifnot(DBI::dbExistsTable(conn, output_table_name))
  query <- dbplyr::sql_render(query)
  DBI::dbExecute(
    conn,
    glue::glue("INSERT INTO {output_table_name} {query}")
  )
}

#' Vérifie la validité du nom de la table de sortie Oracle.
#'
#' @description
#' Cette fonction vérifie que le nom de la table de sortie fourni respecte
#' les contraintes imposées par Oracle :
#' - Le nom doit être une chaîne de caractères.
#' - Le nom doit être entièrement en majuscules, car Oracle stocke et compare
#'   les noms de tables en majuscules. Un nom en minuscules provoquerait une
#'   incohérence : le test d'existence de la table ne détecterait pas une table
#'   déjà existante, puis Oracle échouerait à la création en signalant un
#'   conflit.
#' - La table ne doit pas déjà exister dans la base de données (la comparaison
#'   est effectuée en majuscules pour être robuste).
#'
#' @param output_table_name Character. Le nom de la table de sortie à valider.
#' @param conn DBI connection. La connexion à la base de données Oracle.
#' @return Retourne `output_table_name` de manière invisible si toutes les
#'   vérifications sont satisfaites. Sinon, la fonction lève une erreur avec
#'   un message explicatif.
#'
#' @examples
#' \dontrun{
#' conn <- connect_oracle()
#' check_output_table_name("MA_TABLE", conn) # OK
#' check_output_table_name("ma_table", conn) # Erreur : doit être en majuscules
#' }
#' @export
#' @family utils
check_output_table_name <- function(output_table_name, conn) {
  if (!is.character(output_table_name)) {
    stop(
      "`output_table_name` doit être une chaîne de charactère (character). ",
      "Valeur reçue : ",
      class(output_table_name),
      "."
    )
  }
  if (output_table_name != toupper(output_table_name)) {
    stop(
      "`output_table_name` doit être entièrement en majuscules. ",
      "Oracle stocke les noms de tables en majuscules : un nom en minuscules ",
      "empêche la détetion d'une table existante et provoque une erreur ",
      "lors de la création. Valeur reçue : '",
      output_table_name,
      "'. ",
      "Suggestion : '",
      toupper(output_table_name),
      "'."
    )
  }
  if (DBI::dbExistsTable(conn, output_table_name)) {
    stop(
      "La table '",
      output_table_name,
      "' existe dans la base de données. ",
      "Veuillez choisir un autre nom ou supprimer la table existante."
    )
  }
  invisible(output_table_name)
}

#' Récupération de l'année non archivée la plus ancienne de la table ER_PRS_F.
#' @param conn Connexion à la base de données
#' @return Année non archivée la plus ancienne
#'
#' @export
#' @family utils
get_first_non_archived_year <- function(conn) {
  user_synonyms <- DBI::dbGetQuery(
    conn,
    "SELECT synonym_name
      FROM user_synonyms WHERE synonym_name LIKE 'ER_PRS_F_%'"
  )
  max_archived_year <-
    sub("ER_PRS_F_", "", x = user_synonyms$SYNONYM_NAME, fixed = TRUE) |>
    as.numeric() |>
    max()
  max_archived_year + 1
}

#' Récupération des statistiques des tables
#' @param conn Connexion à la base de données
#' @param table Chaine de caractère indiquant le nom d'une table
#' @references https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_STATS.html#GUID-CA6A56B9-0540-45E9-B1D7-D78769B7714C #nolint
#' @return NULL
#' @export
#' @family utils
gather_table_stats <- function(conn, table) {
  user <- Sys.getenv("USER") |>
    toupper() |>
    dbQuoteIdentifier(con, x = _)
  DBI::dbExecute(
    conn,
    "BEGIN DBMS_STATS.GATHER_TABLE_STATS(:1, :2); END;",
    data = data.frame(user, table)
  )
}

#' Ecriture d'une table lazy vers oracle par batch
#' @description
#' Cette fonction permet d'écrire une table lazy vers Oracle en la découpant
#' en plusieurs batchs selon un critère de date. Cela permet de gérer des
#' volumes de données importants et d'éviter les problèmes de mémoire ou de
#' timeout lors de l'insertion.
#' Elle est particulièrement utile pour les tables du DCIR indexées sur la
#' colonne `FLX_DIS_DTD`.
#' @param conn Connexion à la base de données
#' @param lazy_df Table lazy à écrire
#' @param output_table_name Nom de la table de sortie
#' @param start_date Date de début pour le batch
#' @param end_date Date de fin pour le batch
#' @param dis_dtd_lag_months Nombre de mois de décalage pour la colonne
#' FLX_DIS_DTD si la table à écrire provient du DCIR. Par défaut 6 mois.
#' @param batch_by Taille de batch : "month" ou "year"
#' @param batch_colname Nom de la colonne à utiliser pour le batch. Par défaut
#' utilise "FLX_DIS_DTD" si la table provient du DCIR.
#' @return NULL
#' @export
#' @family utils
write_oracle_table_by_batch <- function(
  conn,
  lazy_df,
  output_table_name,
  start_date,
  end_date,
  dis_dtd_lag_months = 6,
  batch_by = "month",
  batch_colname = NULL
) {
  check_output_table_name(output_table_name, conn)
  stopifnot(
    batch_by %in% c("month", "year")
  )
  is_dcir_table <- "FLX_DIS_DTD" %in% colnames(lazy_df)
  if (is_dcir_table) {
    # For DCIR tables, take into account the lag of input data into SNDS
    batch_colname <- "FLX_DIS_DTD"
    extract_end_date <-
      end_date |>
      lubridate::add_with_rollback(months(dis_dtd_lag_months)) |>
      lubridate::floor_date("months")
  } else {
    extract_end_date <- end_date
  }
  # TODO: if the table is not from DCIR (then it is PMSI), so maybe we should put EXE_SOI_DTD as default #nolint
  stopifnot(
    batch_colname %in% colnames(lazy_df)
  )

  # create range
  batch_range <- seq(
    from = as.Date(start_date),
    to = as.Date(extract_end_date),
    by = batch_by
  )

  pb <- progress::progress_bar$new(
    format = "Extracting :batch (going from :start  to :end) [:bar] :percent in :elapsed (eta: :eta)", # nolint
    total = length(batch_range),
    clear = FALSE,
    width = 80
  )
  pb$tick(0)
  batch_range |>
    purrr::map(function(batch_start) {
      pb$tick(
        tokens = list(
          batch = batch_start,
          start = batch_range[1],
          end = batch_range[length(batch_range)]
        )
      )
      batch_end <- lubridate::ceiling_date(batch_start, unit = batch_by)
      batch_query <- lazy_df |>
        dplyr::filter(
          .data[[batch_colname]] >= as.Date(batch_start) &
            .data[[batch_colname]] < as.Date(batch_end)
        ) |>
        dbplyr::sql_render()
      # write to oracle
      is_first_batch <- batch_start == batch_range[1]

      if (is_first_batch) {
        DBI::dbExecute(
          conn,
          glue::glue("CREATE TABLE {output_table_name} AS {batch_query}")
        )
      } else {
        DBI::dbExecute(
          conn,
          glue::glue("INSERT INTO {output_table_name} {batch_query}")
        )
      }
    })
}

#' extraction des types par de données par colonne
#' @description
#' Fonction pour récupérer le type d'une (ou plusieurs) colonne(s)
#' Utilisé pour faire des UNION ALL entre des tables avec des colonnes
#' `NULL`
#'
#' @param tables character vector nom des tables utilisés
#'
#' @param columns character vector des colonnes supplémentaires
#'
#' @return list de noms de colonnes avec leur type associé
#' @export
#' @family utils
get_columns_type <- function(
  tables,
  columns
) {
  columns_types <- character(0)
  for (column in columns) {
    table_with_column <- purrr::detect(
      tables,
      function(table) column %in% colnames(table)
    )
    if (is.null(table_with_column)) {
      print(glue::glue("la colonne {column} n'est retrouvé dans aucune table"))
      next
    }
    empty_column <- table_with_column |>
      dplyr::select(dplyr::all_of(column)) |>
      utils::head(0) |>
      dplyr::collect()
    columns_types[column] <- class(empty_column[[column]])[1]
  }
  columns_types
}

#' Identifications des jumeaux de même sexe
#'
#' @description
#' En cas d'utilisation simultanée des bases PMSI et DCIR:
#' les jumeaux de même sexe n'étant pas distinguable dans le PMSI,
#' nous les supprimons avec le param `keep_twin` dans la fonction
#' `extract_ccam_acte`
#' Cette fonction ne prend en entrée la même table `patients_ids_table`
#' que les autres fonctions et peut donc servir à trier une cohorte
#' avant d'appeler une fonction afin de n'extraire sans les jumeaux
#' de même sexe
#' Cette fonction identifie donc les jumeaux de même sexe (un BEN_NIR_PSA
#' associé à plusieurs rang gemellaire), ces patients sont donc à exclure
#' (outer join par exemple) des analyses
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param nir_filter lazy table avec colonne `BEN_NIR_PSA`
#'
#' @return lazy table avec colonne `BEN_NIR_PSA` et variable
#' @export
#' @family utils

get_nir_same_sex_twins <- function(
  conn,
  nir_filter = NULL
) {
  ir_ben_r <- tbl_oracle(conn, "IR_BEN_R") |>
    dplyr::select(BEN_NIR_PSA, BEN_RNG_GEM)
  ir_ben_r_arc <- tbl_oracle(conn, "IR_BEN_R_ARC")
  if (!is.null(ir_ben_r_arc)) {
    ir_ben_r <- ir_ben_r |>
      dplyr::union_all(
        ir_ben_r_arc |>
          dplyr::select(BEN_NIR_PSA, BEN_RNG_GEM)
      )
  }
  if (!is.null(nir_filter)) {
    ir_ben_r <- ir_ben_r |>
      dplyr::semi_join(
        nir_filter |>
          dplyr::select(BEN_NIR_PSA),
        by = "BEN_NIR_PSA"
      )
  }
  ir_ben_r |>
    dplyr::group_by(BEN_NIR_PSA) |>
    dplyr::summarise(
      NB_RNG_GEM = dplyr::n_distinct(BEN_RNG_GEM),
      .groups = "drop"
    ) |>
    dplyr::filter(NB_RNG_GEM > 1L) |>
    dplyr::mutate(TOP_JUMEAUX = 1L) |>
    dplyr::select(BEN_NIR_PSA, TOP_JUMEAUX)
}

#' Filtres "qualité" à appliquer aux tables PMSI
#' (cf. https://documentation-snds.health-data-hub.fr/snds/fiches/2023-12-11_synthese_filtres_snds_v1.html#pmsi) #nolint
#' @description
#' Fonction permettant d'appliquer les filtres qualités aux tables PMSI :
#' - Retirer les FINESS doublons (MCO et SSR)
#' - TABLE C : valeurs 0 sur `NIR_RET`, `NAI_RET`, `SEX_RET`, `SEJ_RET`,
#' `FHO_RET`, `PMS_RET`, `DAT_RET`, `COH_NAI_RET` et `COH_SEX_RET`
#' - TABLE CSTC : valeurs 0 sur `NIR_RET`, `NAI_RET`, `SEX_RET`,
#' `ENT_DAT_RET` et `IAS_RET`
#' - TABLE MCO_B : GHM en erreur `GRG_GHM NOT LIKE ‘90%’``
#' - TABLE SSR_B : idem `GRG_GME NOT LIKE '90%'` + `TYP_GEN_RHA IN ('0', '4')`
#' + Exclusion des RHA années n-1 (dupliqué)
#'
#' @param table lazy table La table PMSI
#'
#' @param source character Le champ PMSI ("MCO", "SSR", "RIP" ou "HAD")
#'
#' @param table_suffix character Le type de table ("C", "CSTC", "B", ...)
#'
#' @param year integer L'année de la table
#'
#' @return lazy table La table filtrée
#' @export
#' @family utils

filter_pmsi_quality <- function(table, source, table_suffix, year) {
  if (table_suffix == "C") {
    table <- table |>
      dplyr::filter(
        NIR_RET == "0",
        NAI_RET == "0",
        SEX_RET == "0",
        SEJ_RET == "0",
        FHO_RET == "0",
        PMS_RET == "0"
      )
    if (year >= 2013) {
      table <- table |>
        dplyr::filter(DAT_RET == "0", COH_NAI_RET == "0", COH_SEX_RET == "0")
    }
    if (source %in% c("MCO", "SSR")) {
      table <- table |>
        dplyr::filter(!(ETA_NUM %in% FINESS_DOUBLONS))
    }
  } else if (table_suffix == "CSTC") {
    table <- table |>
      dplyr::filter(
        NIR_RET == "0",
        NAI_RET == "0",
        SEX_RET == "0",
        ENT_DAT_RET == "0",
        IAS_RET == "0"
      )
  } else if (table_suffix == "B" && source == "MCO") {
    table <- table |>
      dplyr::filter(!(GRG_GHM %like% "90%"))
  } else if (table_suffix == "B" && source == "SSR") {
    if (year >= 2013) {
      table <- table |>
        dplyr::filter(!(GRG_GME %like% "90%"))
    }
    if (year >= 2015) {
      table <- table |>
        dplyr::filter(TYP_GEN_RHA %in% c("0", "4"))
    }
    moi_ann_condition <- glue::glue(
      "SUBSTR(MOI_ANN, LENGTH(MOI_ANN) - 3, 4) = '{year}'"
    )
    table <- table |>
      dplyr::filter(dbplyr::sql(moi_ann_condition))
  }
  table
}

#' Concatène les tables annuelles archivées du DCIR
#'
#' @description
#' Les années antérieures à `first_non_archived_year` sont dans des tables
#' avec format `{table_name}_{année}`
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle.
#'
#' @param table_name character Nom de la table DCIR
#'
#' @param start_year integer première année à extraire
#'
#' @param end_year integer dernière année à extraire.
#'
#' @param first_non_archived_year integer première année non archivée.
#'
#' @param columns character vector colonnes à conserver (si présentes)
#'
#' @return lazy table La table concaténée.
#' @export
#' @family utils
tbl_dcir_with_archives <- function(
  conn,
  table_name,
  start_year,
  end_year,
  first_non_archived_year,
  columns
) {
  current_table <- tbl_oracle(conn, table_name) |>
    dplyr::select(dplyr::any_of(columns))
  if (start_year >= first_non_archived_year) {
    return(current_table)
  }

  archived_years <- start_year:min(end_year, first_non_archived_year - 1)

  purrr::map(archived_years, function(year) {
    tbl_oracle(conn, glue::glue("{table_name}_{year}")) |>
      dplyr::select(dplyr::any_of(columns))
  }) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::union_all(current_table)
}

#' Ouvre une table Oracle et vérifie son existence
#'
#' @description
#' Idem `tbl_oracle()`, mais retourne `NULL` au lieu d'une erreur si la table
#' n'existe pas (ORA-00942 / ORA-04043 sous Oracle, "does not exist" ou "no
#' such table" sur les autres bases). Les autres erreurs (droits, connexion,
#' ...) sont renvoyées telles quelles.
#'
#' @param conn DBI connection. Une connexion à la base de données Oracle
#'
#' @param table_name character nom de la table
#'
#' @return lazy table (existe) ou `NULL` (absente).
#'
#' @export
#' @family utils
tbl_oracle_if_exists <- function(conn, table_name) {
  tryCatch(
    tbl_oracle(conn, table_name),
    error = function(e) {
      # dbplyr enveloppe l'erreur de la base : on lit aussi les erreurs
      # parentes, sans modifier `e` pour pouvoir la renvoyer telle quelle
      messages <- character(0)
      error_chain <- e
      while (!is.null(error_chain)) {
        messages <- c(messages, conditionMessage(error_chain))
        error_chain <- error_chain$parent
      }
      if (
        any(
          grepl("ORA-00942|ORA-04043|does not exist|no such table", messages)
        )
      ) {
        return(NULL)
      }
      stop(e)
    }
  )
}

# nolint start
#' Création des codes INSEE à partir des codes géographiques
#'
#' @description
#' Cette fonction permet d'harmoniser les codes "géographiques" entre
#' DCIR et PMSI et de former les codes INSEE
#' (cf. https://documentation-snds.health-data-hub.fr/snds/fiches/localisation_geographique_beneficiaires.html)
#' Données PMSI :
#'  - `BDI_DEP` variable département
#' // DOM codés 9A (971), 9B (972), 9C (973), 9D (974) et 9F (976)
#' // Corse codé en 2A et 2B
#'  - `BDI_COD` variable commune
#'
#' Données DCIR :
#'  - `BEN_RES_DPT` variable département
#' // DOM si régime générale = 097
#' // DOM autres régimes 971 à 976
#' // Corse codé en "20" + 1 chiffre commune
#'  - `BEN_RES_COM` variable commune
#'
#' Les codes INSEE ont 5 caractères et sont formés des 2 derniers chiffres variable département et
#' les 3 chiffres de la variable commune (règles spéciales DOM et Corse)
#'
#' @param table lazy table contenant:
#' `BDI_DEP` si PMSI
#' `BEN_RES_DPT` ET `BEN_RES_COM` si DCIR
#'
#' @param source character soit "PMSI" soit "DCIR" selon le type de données de la table
#'
#' @return lazy table avec `DEP_INSEE` et/ou `COM_INSEE` (DCIR uniquement)
#'
#' @export
#' @family utils
# nolint end
residence_insee <- function(
  table,
  source
) {
  stopifnot(
    source %in% c("PMSI", "DCIR")
  )

  if (source == "PMSI") {
    table <- table |>
      dplyr::mutate(
        DEP_INSEE = dplyr::case_when(
          BDI_DEP == "9A" ~ "971",
          BDI_DEP == "9B" ~ "972",
          BDI_DEP == "9C" ~ "973",
          BDI_DEP == "9D" ~ "974",
          BDI_DEP == "9F" ~ "976",
          TRUE ~ BDI_DEP
        ),
        .before = BDI_DEP
      ) |>
      dplyr::select(-BDI_DEP)

    table
  } else {
    missing_codes <- c("000", "099", "999")
    table |>
      dplyr::mutate(
        COM_INSEE = dplyr::case_when(
          is.na(BEN_RES_DPT) | BEN_RES_DPT %in% missing_codes ~ NA_character_,
          is.na(BEN_RES_COM) | BEN_RES_COM %in% missing_codes ~ NA_character_,
          BEN_RES_DPT == "209" ~ paste0("20", BEN_RES_COM),
          substr(BEN_RES_DPT, 1L, 2L) == "97" ~
            paste0(BEN_RES_DPT, substr(BEN_RES_COM, 2L, 3L)),
          TRUE ~ paste0(substr(BEN_RES_DPT, 2L, 3L), BEN_RES_COM)
        ),
        DEP_INSEE = dplyr::case_when(
          substr(COM_INSEE, 1L, 2L) == "97" ~ substr(COM_INSEE, 1L, 3L),
          !is.na(COM_INSEE) ~ substr(COM_INSEE, 1L, 2L),
          is.na(BEN_RES_DPT) | BEN_RES_DPT %in% c(missing_codes, "097") ~
            NA_character_,
          BEN_RES_DPT == "209" ~ "20",
          substr(BEN_RES_DPT, 1L, 2L) == "97" ~ BEN_RES_DPT,
          TRUE ~ substr(BEN_RES_DPT, 2L, 3L)
        ),
        .before = BEN_RES_DPT
      )
  }
}
