# Cohort helpers for the RWE feasibility analysis.
#
# load_candidates() pulls one row per patient and study population from the
# DuckDB database: everyone with an endometriosis (N80) claim, indexed on that
# claim, and every woman with a pregnancy claim, indexed on the estimated start
# of her first observed pregnancy. Everything after that (cohort criteria,
# funnel, subgroup counts) runs in R on that small, flat table.

# Treatment classes of interest -> column names in the candidate table
treatment_classes <- c(
  "GnRH antagonist" = "tx_gnrh_antagonist",
  "GnRH agonist" = "tx_gnrh_agonist",
  "Combined hormonal contraceptive" = "tx_combined_hormonal",
  "Progestin" = "tx_progestin",
  "Aromatase inhibitor" = "tx_aromatase_inhibitor",
  "NSAID" = "tx_nsaid",
  "Opioid" = "tx_opioid"
)

# Contraceptive methods (drugs.contraceptive_method) -> column names
contraceptive_methods <- c(
  "Combined pill" = "cx_combined_pill",
  "Vaginal ring" = "cx_vaginal_ring",
  "Progestin-only pill" = "cx_progestin_pill",
  "Injection" = "cx_injection"
)

# Subgroup dimensions shared by both populations -> column names
common_dims <- c(
  "Age band" = "age_band",
  "Region" = "region",
  "Plan type" = "plan_type",
  "Urbanicity" = "urbanicity",
  "Index year" = "index_year"
)

# What differs between study populations: wording, the exposure options and
# the extra subgroup dimensions
populations <- list(
  endometriosis = list(
    label = "Endometriosis",
    index = "first endometriosis claim",
    start_step = "Any endometriosis claim",
    claims = "endometriosis claims",
    exposure_label = "Treatment after index",
    exposures = treatment_classes,
    exposure_step = \(x) paste("Received", x),
    default_exposure = "GnRH antagonist",
    dims = c(
      "Baseline pelvic pain" = "baseline_pelvic_pain",
      "Baseline infertility" = "baseline_infertility",
      "Baseline depression or anxiety" = "baseline_depression_anxiety"
    ),
    default_dims = c("age_band", "region")
  ),
  pregnancy = list(
    label = "Pregnancy",
    index = "estimated start of the first observed pregnancy",
    start_step = "Any pregnancy claim",
    claims = "pregnancy claims",
    exposure_label = "Contraceptive in the 12 months before pregnancy",
    exposures = c("Any contraceptive" = "cx_any", contraceptive_methods,
                  "Conceived on a contraceptive" = "cx_at_conception"),
    exposure_step = \(x) if (x == "Conceived on a contraceptive") x else paste(x, "in 12 months before"),
    default_exposure = "Any contraceptive",
    dims = c(
      "Contraceptive method" = "contraceptive_method",
      "Conceived on a contraceptive" = "conceived_on_contraceptive",
      "Pregnancy outcome" = "pregnancy_outcome"
    ),
    default_dims = c("age_band", "contraceptive_method")
  )
)

population_choices <- setNames(names(populations), vapply(populations, \(p) p$label, ""))
population_dims <- function(population) c(common_dims, populations[[population]]$dims)

# Demographics and the enrollment spell around the index date, for an index
# CTE `ix` with patient_id, index_date and n_index_claims
index_select <- "
  idx AS (
    SELECT
      ix.patient_id, p.sex, year(ix.index_date) - p.birth_year AS age_at_index,
      p.region, p.urbanicity, p.plan_type,
      ix.index_date, year(ix.index_date) AS index_year, ix.n_index_claims,
      date_diff('day', en.start_date, ix.index_date) AS pre_enrolled_days,
      date_diff('day', ix.index_date, en.end_date) AS post_enrolled_days,
      en.rx_coverage
    FROM ix
    JOIN patients p USING (patient_id)
    LEFT JOIN enrollment en
      ON en.patient_id = ix.patient_id
     AND ix.index_date BETWEEN en.start_date AND en.end_date
  )"

load_endometriosis <- function(con) {
  tx_cols <- sprintf(
    "bool_or(r.drug_class = '%s') AS %s",
    names(treatment_classes), treatment_classes
  )

  sql <- paste0("
    WITH ix AS (
      SELECT patient_id, MIN(service_date) AS index_date, COUNT(*) AS n_index_claims
      FROM diagnoses
      WHERE dx_code LIKE 'N80%'
      GROUP BY patient_id
    ),", index_select, ",
    -- Baseline: 12 months before index, including the index date
    baseline AS (
      SELECT
        d.patient_id,
        bool_or(d.dx_code IN ('R10.2', 'N94.6', 'N94.10')) AS baseline_pelvic_pain,
        bool_or(d.dx_code = 'N97.9') AS baseline_infertility,
        bool_or(d.dx_code IN ('F32.9', 'F41.9')) AS baseline_depression_anxiety
      FROM diagnoses d
      JOIN ix USING (patient_id)
      WHERE d.service_date BETWEEN ix.index_date - INTERVAL 365 DAY AND ix.index_date
      GROUP BY d.patient_id
    ),
    -- Treatment: any fill on or after index
    tx AS (
      SELECT r.patient_id, ", paste(tx_cols, collapse = ", "), "
      FROM prescriptions r
      JOIN ix USING (patient_id)
      WHERE r.fill_date >= ix.index_date
      GROUP BY r.patient_id
    )
    SELECT *
    FROM idx
    LEFT JOIN baseline USING (patient_id)
    LEFT JOIN tx USING (patient_id)
    ORDER BY patient_id
  ")

  DBI::dbGetQuery(con, sql) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      dplyr::across(c(dplyr::starts_with("baseline_"), dplyr::starts_with("tx_")), \(x) dplyr::coalesce(x, FALSE)),
      dplyr::across(dplyr::starts_with("baseline_"), \(x) factor(ifelse(x, "Yes", "No"), levels = c("No", "Yes")))
    )
}

# Pregnancy: the first observed pregnancy per woman. Claims within 300 days of
# her first pregnancy claim form the episode. The start is estimated as 273
# days before a delivery, or 35 days before the first claim when no delivery
# is seen (a loss, or still pregnant at the end of the data).
load_pregnancy <- function(con) {
  cx_cols <- sprintf(
    "bool_or(g.contraceptive_method = '%s') AS %s",
    names(contraceptive_methods), contraceptive_methods
  )

  sql <- paste0("
    WITH preg_dx AS (
      SELECT patient_id, service_date, dx_code
      FROM diagnoses
      WHERE dx_code LIKE 'O%' OR dx_code LIKE 'Z34%' OR dx_code LIKE 'Z37%'
         OR dx_code IN ('Z32.01', 'Z33.1')
    ),
    first_claim AS (
      SELECT patient_id, MIN(service_date) AS first_date FROM preg_dx GROUP BY patient_id
    ),
    episode AS (
      SELECT
        d.patient_id, f.first_date, COUNT(*) AS n_index_claims,
        MIN(d.service_date) FILTER (WHERE d.dx_code IN ('O80', 'O82') OR d.dx_code LIKE 'Z37%') AS delivery_date,
        MIN(d.service_date) FILTER (WHERE d.dx_code LIKE 'O03%') AS loss_date
      FROM preg_dx d
      JOIN first_claim f USING (patient_id)
      WHERE d.service_date <= f.first_date + INTERVAL 300 DAY
      GROUP BY d.patient_id, f.first_date
    ),
    ix AS (
      SELECT
        patient_id, n_index_claims,
        CAST(CASE WHEN delivery_date IS NOT NULL THEN delivery_date - INTERVAL 273 DAY
                  ELSE first_date - INTERVAL 35 DAY END AS DATE) AS index_date,
        CASE WHEN delivery_date IS NOT NULL THEN 'Live birth'
             WHEN loss_date IS NOT NULL THEN 'Pregnancy loss'
             ELSE 'Not observed' END AS pregnancy_outcome
      FROM episode
    ),", index_select, ",
    -- Contraceptive fills in the 12 months before the pregnancy start
    cx AS (
      SELECT
        r.patient_id, TRUE AS cx_any, ", paste(cx_cols, collapse = ", "), ",
        bool_or(r.fill_date + CAST(r.days_supply AS INTEGER) > ix.index_date) AS cx_at_conception,
        arg_max(g.contraceptive_method, r.fill_date) AS contraceptive_method
      FROM prescriptions r
      JOIN drugs g USING (drug_name)
      JOIN ix USING (patient_id)
      WHERE g.contraceptive_method IS NOT NULL
        AND r.fill_date BETWEEN ix.index_date - INTERVAL 365 DAY AND ix.index_date
      GROUP BY r.patient_id
    )
    SELECT idx.*, ix.pregnancy_outcome, cx.* EXCLUDE (patient_id)
    FROM idx
    JOIN ix USING (patient_id)
    LEFT JOIN cx USING (patient_id)
    ORDER BY patient_id
  ")

  DBI::dbGetQuery(con, sql) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      dplyr::across(dplyr::starts_with("cx_"), \(x) dplyr::coalesce(x, FALSE)),
      contraceptive_method = factor(dplyr::coalesce(contraceptive_method, "None"),
                                    levels = c("None", names(contraceptive_methods))),
      conceived_on_contraceptive = factor(ifelse(cx_at_conception, "Yes", "No"), levels = c("No", "Yes")),
      pregnancy_outcome = factor(pregnancy_outcome, levels = c("Live birth", "Pregnancy loss", "Not observed"))
    )
}

load_candidates <- function(con) {
  dplyr::bind_rows(
    endometriosis = load_endometriosis(con),
    pregnancy = load_pregnancy(con),
    .id = "population"
  ) |>
    dplyr::mutate(
      age_band = cut(
        age_at_index,
        breaks = c(-Inf, 17, 24, 34, 44, 50, Inf),
        labels = c("<18", "18-24", "25-34", "35-44", "45-50", ">50")
      ),
      index_year = factor(index_year)
    )
}

# Diagnosis code criteria -----------------------------------------------------

# Time windows for diagnosis criteria, relative to the index date
dx_windows <- c(
  "12 months before index (baseline)" = "baseline",
  "Any time before index" = "before",
  "Any time after index" = "after",
  "Any time" = "any"
)

# Claims for the candidate patients with days from each population's index
# date. A patient in both populations appears once per population.
event_columns <- c(
  diagnoses = "service_date, setting, dx_code",
  prescriptions = "fill_date, drug_name, drug_class, days_supply"
)

load_candidate_events <- function(con, candidates, table = c("diagnoses", "prescriptions")) {
  table <- match.arg(table)
  date_col <- if (table == "diagnoses") "service_date" else "fill_date"
  duckdb::duckdb_register(con, "candidate_index", dplyr::select(candidates, population, patient_id, index_date),
                          overwrite = TRUE)
  on.exit(duckdb::duckdb_unregister(con, "candidate_index"))
  DBI::dbGetQuery(con, sprintf("
    SELECT i.population, t.patient_id, %s,
           date_diff('day', i.index_date, t.%s) AS days_from_index
    FROM %s t
    JOIN candidate_index i USING (patient_id)
    ORDER BY i.population, t.patient_id, t.%s
  ", event_columns[[table]], date_col, table, date_col)) |>
    tibble::as_tibble()
}

load_dx_codes <- function(con) {
  tibble::as_tibble(DBI::dbGetQuery(con, "SELECT * FROM dx_codes ORDER BY dx_code"))
}

# Choices for code pickers: 3-character prefixes ("G43*") plus single codes.
# A value ending in "*" matches every code that starts with it.
dx_code_choices <- function(dx_codes) {
  groups <- dx_codes |>
    dplyr::group_by(stem = substr(dx_code, 1, 3)) |>
    dplyr::summarise(category = dplyr::first(category), n = dplyr::n()) |>
    dplyr::filter(n > 1)
  list(
    "Code groups" = setNames(
      paste0(groups$stem, "*"),
      sprintf("%s* - %s (%d codes)", groups$stem, groups$category, groups$n)
    ),
    "Codes" = setNames(dx_codes$dx_code, paste(dx_codes$dx_code, dx_codes$description, sep = " - "))
  )
}

code_matches <- function(codes, selection) {
  if (endsWith(selection, "*")) {
    startsWith(codes, sub("*", "", selection, fixed = TRUE))
  } else {
    codes == selection
  }
}

# Patients with a matching claim in the window. With mode = "all", a patient
# needs a match for every selection (each code or code group).
patients_with_dx <- function(dx, selections, window = "baseline", mode = "any") {
  days <- dx$days_from_index
  in_window <- switch(window,
    baseline = days >= -365 & days <= 0,
    before = days <= 0,
    after = days >= 0,
    any = rep(TRUE, length(days))
  )
  dx <- dx[in_window, ]
  hits <- lapply(selections, \(s) unique(dx$patient_id[code_matches(dx$dx_code, s)]))
  if (mode == "all") Reduce(intersect, hits) else unique(unlist(hits))
}

# Short label for a set of codes, e.g. "G43*, K58.9 +2 more"
codes_label <- function(selections, max_shown = 3) {
  shown <- paste(head(selections, max_shown), collapse = ", ")
  extra <- length(selections) - max_shown
  if (extra > 0) paste0(shown, " +", extra, " more") else shown
}

# Apply cohort criteria step by step. `candidates` and `dx` hold one study
# population (criteria$population). Returns the patients kept and an
# attrition table (one row per step, in order). `dx` is needed only when the
# criteria include diagnosis codes. Chat filter IDs are "population patient_id".
apply_criteria <- function(candidates, criteria, dx = NULL) {
  days <- function(months) round(months * 365.25 / 12)
  spec <- populations[[criteria$population %||% "endometriosis"]]

  steps <- list()
  steps[[spec$start_step]] <- rep(TRUE, nrow(candidates))
  if (!is.null(criteria$chat_ids)) {
    steps[[paste("Chat filter:", criteria$chat_title %||% "custom")]] <-
      paste(candidates$population, candidates$patient_id) %in% criteria$chat_ids
  }
  if (criteria$female_only) {
    steps[["Female"]] <- candidates$sex == "F"
  }
  steps[[sprintf("Age %d-%d at index", criteria$age[1], criteria$age[2])]] <-
    dplyr::between(candidates$age_at_index, criteria$age[1], criteria$age[2])
  steps[[sprintf("Index year %d-%d", criteria$years[1], criteria$years[2])]] <-
    dplyr::between(as.integer(as.character(candidates$index_year)), criteria$years[1], criteria$years[2])
  if (criteria$min_claims > 1) {
    steps[[sprintf("%d+ %s", criteria$min_claims, spec$claims)]] <- candidates$n_index_claims >= criteria$min_claims
  }
  if (criteria$pre_months > 0) {
    steps[[sprintf("%d months enrolled before index", criteria$pre_months)]] <-
      candidates$pre_enrolled_days >= days(criteria$pre_months)
  }
  if (criteria$post_months > 0) {
    steps[[sprintf("%d months enrolled after index", criteria$post_months)]] <-
      candidates$post_enrolled_days >= days(criteria$post_months)
  }
  if (criteria$rx_coverage) {
    steps[["Pharmacy coverage"]] <- candidates$rx_coverage %in% "Y"
  }
  window_label <- c(baseline = "baseline", before = "before index", after = "after index", any = "any time")[[
    criteria$dx_window %||% "baseline"
  ]]
  if (length(criteria$dx_include)) {
    ids <- patients_with_dx(dx, criteria$dx_include, criteria$dx_window, criteria$dx_include_mode %||% "any")
    steps[[sprintf("Has %s of %s (%s)", criteria$dx_include_mode %||% "any", codes_label(criteria$dx_include), window_label)]] <-
      candidates$patient_id %in% ids
  }
  if (length(criteria$dx_exclude)) {
    ids <- patients_with_dx(dx, criteria$dx_exclude, criteria$dx_window)
    steps[[sprintf("None of %s (%s)", codes_label(criteria$dx_exclude), window_label)]] <-
      !candidates$patient_id %in% ids
  }
  # Skipped while the sidebar catches up after a population switch
  if (criteria$treatment %in% names(spec$exposures)) {
    steps[[spec$exposure_step(criteria$treatment)]] <- candidates[[spec$exposures[[criteria$treatment]]]]
  }

  # Missing values (e.g. no enrollment spell at index) fail the step
  steps <- lapply(steps, \(x) dplyr::coalesce(x, FALSE))
  kept <- Reduce(`&`, steps, accumulate = TRUE)
  attrition <- tibble::tibble(
    step = factor(names(steps), levels = names(steps)),
    n = vapply(kept, sum, numeric(1))
  )

  list(cohort = candidates[kept[[length(kept)]], ], attrition = attrition)
}

# Count patients in every combination of one or two subgroup dimensions,
# including empty combinations.
subgroup_counts <- function(cohort, row_dim, col_dim = NULL) {
  dims <- c(row_dim, col_dim)
  cohort |>
    dplyr::mutate(dplyr::across(dplyr::all_of(dims), \(x) droplevels(factor(x)))) |>
    dplyr::count(dplyr::across(dplyr::all_of(dims)), .drop = FALSE)
}

# Options for the exposure picker of a population
exposure_choices <- function(population) {
  c("Not required" = "Any", names(populations[[population]]$exposures))
}
