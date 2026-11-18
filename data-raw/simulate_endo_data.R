# Simulate a synthetic, claims-like database for the workshop.
#
# Every value below is generated from hand-picked parameters. No real patient
# data, licensed database, or summary statistics derived from one are used.
#
# The population is a general commercially insured one (men, women, children,
# older adults) with routine claims. Endometriosis is enriched well above real
# prevalence so that the analytic cohort is large enough to split by subgroup.
# Women also have pregnancy episodes (prenatal care, delivery or loss) and
# contraceptive fills before some of them, for a second study population.
#
# Output: data/rwe.duckdb with tables
#   patients       one row per enrollee (demographics, plan)
#   enrollment     coverage spells (1-2 per enrollee)
#   diagnoses      one row per diagnosis claim line
#   procedures     one row per procedure claim line
#   prescriptions  one row per pharmacy fill
#   dx_codes       diagnosis code lookup
#   drugs          drug lookup
#
# Run from the project root:  Rscript data-raw/simulate_endo_data.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(DBI)
})

set.seed(20261028)

n_enrollees <- 500000
window_start <- as.Date("2018-01-01")
window_end <- as.Date("2023-12-31")
db_path <- "data/rwe.duckdb"

# Helpers ---------------------------------------------------------------------

# Uniform random date between `from` and `to` (inclusive, vectorized)
draw_dates <- function(from, to) {
  from + floor(runif(length(from)) * (as.numeric(to - from) + 1))
}

draw_values <- function(n, values, probs) sample(values, n, replace = TRUE, prob = probs)

# Keep only events that fall inside a patient's enrolled time
keep_enrolled <- function(events, date_col) {
  events |>
    inner_join(spans, by = "patient_id") |>
    filter(
      .data[[date_col]] >= enroll_start,
      .data[[date_col]] <= enroll_end,
      is.na(gap_start) | .data[[date_col]] < gap_start | .data[[date_col]] > gap_end
    ) |>
    select(-enroll_start, -enroll_end, -gap_start, -gap_end)
}

# Population ------------------------------------------------------------------

age_2021 <- c(
  sample(0:17, n_enrollees, replace = TRUE),
  sample(18:34, n_enrollees, replace = TRUE),
  sample(35:49, n_enrollees, replace = TRUE),
  sample(50:64, n_enrollees, replace = TRUE),
  sample(65:80, n_enrollees, replace = TRUE)
)[seq_len(n_enrollees) + n_enrollees * (draw_values(n_enrollees, 1:5, c(0.22, 0.24, 0.22, 0.25, 0.07)) - 1)]

patients <- tibble(
  patient_id = sprintf("P%07d", sample(1000000:9999999, n_enrollees)),
  sex = draw_values(n_enrollees, c("F", "M"), c(0.51, 0.49)),
  birth_year = 2021L - age_2021,
  region = draw_values(n_enrollees, c("Northeast", "Midwest", "South", "West"), c(0.18, 0.21, 0.38, 0.23)),
  urbanicity = draw_values(n_enrollees, c("Urban", "Rural"), c(0.82, 0.18)),
  plan_type = draw_values(n_enrollees, c("PPO", "HMO", "HDHP", "POS", "Other"), c(0.50, 0.15, 0.22, 0.08, 0.05))
)

# Enrollment ------------------------------------------------------------------

# ~55% are enrolled from the start of the window; the rest join later
enroll_start <- if_else(
  runif(n_enrollees) < 0.55,
  window_start,
  floor_date(draw_dates(rep(window_start, n_enrollees), as.Date("2023-06-30")), "month")
)
enroll_end <- pmin(window_end, ceiling_date(enroll_start + 90 + round(rexp(n_enrollees, 1 / 1800)), "month") - 1)

# ~8% of enrollees with long coverage have a gap in the middle
span_days <- as.numeric(enroll_end - enroll_start)
has_gap <- runif(n_enrollees) < 0.08 & span_days > 520
gap_start <- floor_date(enroll_start + 120 + floor(runif(n_enrollees) * pmax(span_days - 400, 1)), "month")
gap_end <- gap_start %m+% months(sample(2:6, n_enrollees, replace = TRUE)) - 1

spans <- tibble(
  patient_id = patients$patient_id,
  enroll_start = enroll_start,
  enroll_end = enroll_end,
  gap_start = if_else(has_gap, gap_start, as.Date(NA)),
  gap_end = if_else(has_gap, gap_end, as.Date(NA))
)

rx_coverage <- draw_values(n_enrollees, c("Y", "N"), c(0.90, 0.10))

enrollment <- bind_rows(
  spans |> transmute(patient_id, start_date = enroll_start, end_date = coalesce(gap_start - 1, enroll_end)),
  spans |> filter(!is.na(gap_start)) |> transmute(patient_id, start_date = gap_end + 1, end_date = enroll_end)
) |>
  left_join(tibble(patient_id = patients$patient_id, rx_coverage = rx_coverage), by = "patient_id") |>
  arrange(patient_id, start_date)

rx_patients <- patients$patient_id[rx_coverage == "Y"]

# Working table of per-enrollee attributes (not exported)
pop <- patients |>
  bind_cols(select(spans, -patient_id)) |>
  mutate(
    years_enrolled = as.numeric(enroll_end - enroll_start + 1) / 365.25,
    age_mid = year(enroll_start + (enroll_end - enroll_start) / 2) - birth_year,
    demo_group = case_when(
      age_mid < 18 ~ "child",
      sex == "F" & age_mid < 50 ~ "f_adult",
      sex == "F" ~ "f_older",
      age_mid < 50 ~ "m_adult",
      TRUE ~ "m_older"
    )
  )

# Code lookups ----------------------------------------------------------------

# Diagnosis codes live in data-raw/dx_codes.csv (real ICD-10-CM codes). Each
# background code has a demographic profile and a relative weight; profiles
# map to weights for the five demographic groups below.
profile_weights <- tribble(
  ~profile,   ~child, ~f_adult, ~f_older, ~m_adult, ~m_older,
  "none",     0,      0,        0,        0,        0,
  "all",      1,      1,        1,        1,        1,
  "child",    1,      0,        0,        0,        0,
  "young",    1,      1,        0.4,      1,        0.4,
  "nonchild", 0.1,    1,        1,        1,        1,
  "older",    0,      0.25,     1,        0.25,     1,
  "female",   0.1,    1,        1,        0,        0,
  "f_adult",  0.05,   1,        0.1,      0,        0,
  "f_older",  0,      0.15,     1,        0,        0,
  "m_adult",  0,      0,        0,        1,        0.6,
  "m_older",  0,      0,        0,        0.15,     1
)

dx_codes <- readr::read_csv("data-raw/dx_codes.csv", col_types = "ccccd") |>
  select(dx_code, description, category, profile, weight)

bg_codes <- dx_codes |>
  filter(weight > 0) |>
  inner_join(profile_weights, by = "profile") |>
  mutate(across(child:m_older, \(w) w * weight))

dx_codes <- select(dx_codes, dx_code, description, category)

drugs <- tribble(
  ~drug_class,                         ~drug_name,                                    ~days_supply, ~p_refill, ~contraceptive_method,
  "NSAID",                             "ibuprofen",                                   30,           0.40,      NA,
  "NSAID",                             "naproxen",                                    30,           0.40,      NA,
  "Combined hormonal contraceptive",   "ethinyl estradiol/norethindrone",             28,           0.85,      "Combined pill",
  "Combined hormonal contraceptive",   "ethinyl estradiol/levonorgestrel",            28,           0.85,      "Combined pill",
  "Combined hormonal contraceptive",   "etonogestrel/ethinyl estradiol vaginal ring", 28,           0.80,      "Vaginal ring",
  "Progestin-only contraceptive",      "norethindrone 0.35 mg",                       28,           0.80,      "Progestin-only pill",
  "Progestin",                         "norethindrone acetate",                       30,           0.80,      NA,
  "Progestin",                         "medroxyprogesterone acetate injection",       90,           0.70,      "Injection",
  "GnRH agonist",                      "leuprolide acetate depot",                    90,           0.50,      NA,
  "GnRH antagonist",                   "elagolix",                                    30,           0.75,      NA,
  "GnRH antagonist",                   "relugolix/estradiol/norethindrone acetate",   30,           0.78,      NA,
  "Aromatase inhibitor",               "letrozole",                                   30,           0.70,      NA,
  "Opioid",                            "hydrocodone/acetaminophen",                   7,            0.30,      NA,
  "Opioid",                            "tramadol",                                    10,           0.30,      NA,
  "SSRI",                              "sertraline",                                  30,           0.85,      NA,
  "ACE inhibitor",                     "lisinopril",                                  30,           0.88,      NA,
  "Statin",                            "atorvastatin",                                30,           0.88,      NA,
  "Biguanide",                         "metformin",                                   30,           0.88,      NA,
  "Thyroid hormone",                   "levothyroxine",                               30,           0.92,      NA,
  "Beta agonist",                      "albuterol inhaler",                           30,           0.60,      NA,
  "Proton pump inhibitor",             "omeprazole",                                  30,           0.80,      NA,
  "Antibiotic",                        "amoxicillin",                                 10,           0,         NA,
  "Antibiotic",                        "azithromycin",                                5,            0,         NA,
  "Muscle relaxant",                   "cyclobenzaprine",                             10,           0.20,      NA,
  "Corticosteroid",                    "prednisone",                                  7,            0,         NA
)

# Drugs that prevent pregnancy. Note the progestin class holds both a
# contraceptive (the injection) and an endometriosis treatment.
contraceptive_drugs <- drugs$drug_name[!is.na(drugs$contraceptive_method)]

# Expand first fills (patient_id, drug_name, first_fill) into refill histories
expand_fills <- function(starts) {
  starts |>
    filter(patient_id %in% rx_patients) |>
    left_join(select(drugs, -contraceptive_method), by = "drug_name") |>
    mutate(n_fills = 1 + rgeom(n(), 1 - p_refill)) |>
    uncount(n_fills) |>
    group_by(patient_id, drug_name, first_fill) |>
    mutate(fill_date = first_fill + cumsum(lag(days_supply + sample(-3:10, n(), replace = TRUE), default = 0))) |>
    ungroup() |>
    transmute(patient_id, fill_date, drug_name, drug_class, days_supply)
}

# Endometriosis cases ---------------------------------------------------------

# A candidate index date inside each enrollee's coverage; case status depends
# on sex and age at that date. Most cases are women 18-50, a few fall outside
# that range, and a handful of men carry a miscoded N80 claim.
candidate_index <- draw_dates(pop$enroll_start, pop$enroll_end)
age_at_candidate <- year(candidate_index) - pop$birth_year
case_prob <- case_when(
  pop$sex == "F" & age_at_candidate >= 18 & age_at_candidate <= 50 ~ 0.15,
  pop$sex == "F" & age_at_candidate >= 13 & age_at_candidate <= 60 ~ 0.015,
  pop$sex == "M" & age_at_candidate >= 18 ~ 0.0005,
  TRUE ~ 0
)
is_case <- runif(n_enrollees) < case_prob

pt <- pop |>
  mutate(index_date = candidate_index, age = age_at_candidate) |>
  filter(is_case, sex == "F")
n_cases <- nrow(pt)

dx_miscoded <- pop |>
  mutate(service_date = candidate_index) |>
  filter(is_case, sex == "M") |>
  transmute(patient_id, service_date, setting = "Outpatient", dx_code = "N80.9")

endo_code <- draw_values(
  n_cases,
  c("N80.9", "N80.1", "N80.3", "N80.0", "N80.8", "N80.4", "N80.2", "N80.5", "N80.6"),
  c(0.36, 0.20, 0.19, 0.11, 0.06, 0.03, 0.02, 0.02, 0.01)
)

dx_index <- pt |>
  transmute(
    patient_id,
    service_date = index_date,
    setting = draw_values(n(), c("Outpatient", "Inpatient", "Emergency"), c(0.93, 0.03, 0.04)),
    dx_code = endo_code
  )

# Follow-up endometriosis claims: ~35% of cases have only the index claim,
# which matters for case definitions requiring 2+ claims
dx_followup <- pt |>
  mutate(dx_code = endo_code, n = ifelse(runif(n()) < 0.35, 0, 1 + rpois(n(), 1.8))) |>
  uncount(n) |>
  transmute(
    patient_id,
    service_date = draw_dates(index_date + 1, pmax(enroll_end, index_date + 1)),
    setting = draw_values(n(), c("Outpatient", "Inpatient", "Emergency"), c(0.95, 0.02, 0.03)),
    dx_code
  )

# Comorbidity prevalence among cases, with simple age effects
comorbid_prob <- function(code, age) {
  switch(code,
    "R10.2"   = rep(0.55, length(age)),
    "N94.6"   = ifelse(age < 30, 0.50, 0.35),
    "N94.10"  = rep(0.15, length(age)),
    "N97.9"   = ifelse(age >= 25 & age < 40, 0.24, 0.06),
    "D25.9"   = ifelse(age >= 35, 0.22, 0.05),
    "F32.9"   = rep(0.20, length(age)),
    "F41.9"   = rep(0.22, length(age)),
    "K58.9"   = rep(0.10, length(age)),
    "G43.909" = rep(0.12, length(age))
  )
}

comorbid_codes <- c("R10.2", "N94.6", "N94.10", "N97.9", "D25.9", "F32.9", "F41.9", "K58.9", "G43.909")
has_comorbid <- sapply(comorbid_codes, function(code) runif(n_cases) < comorbid_prob(code, pt$age))
colnames(has_comorbid) <- comorbid_codes

dx_comorbid <- as_tibble(has_comorbid) |>
  mutate(patient_id = pt$patient_id, enroll_start = pt$enroll_start, enroll_end = pt$enroll_end) |>
  pivot_longer(all_of(comorbid_codes), names_to = "dx_code", values_to = "has") |>
  filter(has) |>
  mutate(n = 1 + rpois(n(), 1)) |>
  uncount(n) |>
  transmute(
    patient_id,
    service_date = draw_dates(enroll_start, enroll_end),
    setting = draw_values(n(), c("Outpatient", "Emergency"), c(0.96, 0.04)),
    dx_code
  )

proc_rows <- function(has, procedure, dates, setting_probs) {
  tibble(
    patient_id = pt$patient_id[has],
    service_date = dates[has],
    procedure = procedure,
    setting = draw_values(sum(has), names(setting_probs), setting_probs)
  )
}

post_end <- pmax(pt$enroll_end, pt$index_date + 1)
hyst_prob <- case_when(pt$age < 30 ~ 0.01, pt$age < 40 ~ 0.05, TRUE ~ 0.14)

proc_cases <- bind_rows(
  proc_rows(runif(n_cases) < 0.60, "Pelvic ultrasound",
            pt$index_date - floor(runif(n_cases) * 60), c(Outpatient = 1)),
  proc_rows(runif(n_cases) < 0.08, "Pelvic MRI",
            pt$index_date + floor(runif(n_cases) * 60), c(Outpatient = 1)),
  proc_rows(runif(n_cases) < 0.28, "Laparoscopy (diagnostic or excision)",
            pt$index_date + floor(runif(n_cases) * 90), c(Outpatient = 0.85, Inpatient = 0.15)),
  proc_rows(runif(n_cases) < hyst_prob, "Hysterectomy",
            draw_dates(pmin(pt$index_date + 90, post_end), post_end), c(Outpatient = 0.60, Inpatient = 0.40))
)

idx_year <- year(pt$index_date)
has_mood <- has_comorbid[, "F32.9"] | has_comorbid[, "F41.9"]

# Probability of starting each class after index. GnRH antagonists are the
# deliberately sparse class: uptake grows by year and is lower for younger
# patients, HMO/HDHP plans, and rural areas, so some subgroups get thin.
class_prob <- list(
  "NSAID" = rep(0.55, n_cases),
  "Combined hormonal contraceptive" = case_when(pt$age < 30 ~ 0.58, pt$age >= 40 ~ 0.27, TRUE ~ 0.45),
  "Progestin" = rep(0.22, n_cases),
  "GnRH agonist" = (0.08 - 0.008 * (idx_year - 2018)) * ifelse(pt$age >= 35, 1.3, 1),
  "GnRH antagonist" = c(0.03, 0.06, 0.09, 0.12, 0.15, 0.19)[idx_year - 2017] *
    case_when(pt$age < 25 ~ 0.5, pt$age >= 35 ~ 1.3, TRUE ~ 1) *
    ifelse(pt$plan_type %in% c("HMO", "HDHP"), 0.6, 1) *
    ifelse(pt$urbanicity == "Rural", 0.7, 1),
  "Aromatase inhibitor" = rep(0.015, n_cases),
  "Opioid" = rep(0.18, n_cases),
  "SSRI" = ifelse(has_mood, 0.65, 0.03)
)

relugolix_available <- pt$index_date >= as.Date("2022-08-01")

rx_cases <- bind_rows(lapply(names(class_prob), function(cls) {
  starts_class <- runif(n_cases) < class_prob[[cls]]
  drug <- sample(drugs$drug_name[drugs$drug_class == cls], n_cases, replace = TRUE)
  if (cls == "GnRH antagonist") {
    drug <- ifelse(relugolix_available, drug, "elagolix")
  }
  tibble(patient_id = pt$patient_id, drug_name = drug, first_fill = pt$index_date + round(rexp(n_cases, 1 / 45)))[starts_class, ]
})) |>
  expand_fills()

# Look-alikes -----------------------------------------------------------------

# Non-case women of reproductive age with gynecologic pain workups but no N80
# code: they share symptoms, imaging, and drugs with cases, so filtering on
# anything other than the diagnosis pulls them in.
lookalike <- pop |>
  filter(!is_case, sex == "F", age_mid >= 15, age_mid <= 50) |>
  filter(runif(n()) < 0.10)

dx_lookalike <- lookalike |>
  select(patient_id, enroll_start, enroll_end) |>
  crossing(dx_code = c("R10.2", "N94.6", "N94.10")) |>
  filter(runif(n()) < c(R10.2 = 0.7, N94.6 = 0.5, N94.10 = 0.15)[dx_code]) |>
  mutate(n = 1 + rpois(n(), 1)) |>
  uncount(n) |>
  transmute(patient_id, service_date = draw_dates(enroll_start, enroll_end), setting = "Outpatient", dx_code)

proc_lookalike <- lookalike |>
  filter(runif(n()) < 0.40) |>
  transmute(patient_id, service_date = draw_dates(enroll_start, enroll_end), procedure = "Pelvic ultrasound", setting = "Outpatient")

rx_lookalike <- lookalike |>
  crossing(drug_class = c("NSAID", "Combined hormonal contraceptive", "Progestin")) |>
  filter(runif(n()) < c(NSAID = 0.45, `Combined hormonal contraceptive` = 0.35, Progestin = 0.08)[drug_class]) |>
  mutate(
    drug_name = vapply(drug_class, function(cls) sample(drugs$drug_name[drugs$drug_class == cls], 1), ""),
    first_fill = draw_dates(enroll_start, enroll_end)
  ) |>
  select(patient_id, drug_name, first_fill) |>
  expand_fills()

# Pregnancies -----------------------------------------------------------------

# Pregnancy episodes for women, at age-specific yearly rates. Conceptions can
# fall up to 9 months before enrollment (delivery seen, start not) and right
# up to the end of enrollment (still pregnant), so some episodes are partial.
# A few pregnancies are at ages 13-14 or over 50, to test the age criterion.
preg_rate <- function(age) {
  case_when(
    age < 13 ~ 0, age < 15 ~ 0.003, age < 20 ~ 0.04, age < 25 ~ 0.10, age < 35 ~ 0.13,
    age < 40 ~ 0.07, age < 45 ~ 0.02, age <= 50 ~ 0.004, age <= 55 ~ 0.0005, TRUE ~ 0
  )
}

preg <- pop |>
  filter(sex == "F") |>
  mutate(n = rpois(n(), preg_rate(age_mid) * (years_enrolled + 0.75))) |>
  filter(n > 0) |>
  uncount(n) |>
  mutate(conception = draw_dates(enroll_start - 270, enroll_end)) |>
  arrange(patient_id, conception) |>
  group_by(patient_id) |>
  filter(row_number() == 1 | as.numeric(conception - lag(conception)) > 450) |>
  mutate(first_seen = row_number() == 1) |>
  ungroup() |>
  filter(year(conception) - birth_year >= 13) |>
  mutate(
    age = year(conception) - birth_year,
    live_birth = runif(n()) < 0.80,
    outcome_date = conception + ifelse(live_birth, pmin(pmax(round(rnorm(n(), 270, 9)), 245), 294), sample(49:126, n(), replace = TRUE)),
    prenatal_code = case_when(
      runif(n()) < ifelse(age >= 35, 0.5, 0.08) ~ "O09.90",
      first_seen & runif(n()) < 0.5 ~ "Z34.00",
      TRUE ~ "Z34.90"
    ),
    cesarean = live_birth & runif(n()) < 0.32
  )
n_preg <- nrow(preg)

# Claims for a random share `p` of pregnancies, `days` after an anchor date
preg_claims <- function(df, p, anchor, days, code, setting = "Outpatient") {
  df <- df[runif(nrow(df)) < p, ]
  dates <- df[[anchor]] + days[sample.int(length(days), nrow(df), replace = TRUE)]
  tibble(patient_id = df$patient_id, service_date = dates, setting = setting, dx_code = code)
}
lb <- filter(preg, live_birth)
loss <- filter(preg, !live_birth)

dx_preg <- bind_rows(
  preg_claims(preg, 0.60, "conception", 28:49, "Z32.01"),
  # Prenatal visits: about 9 for live births, 0-2 before a loss
  preg |>
    mutate(n = ifelse(live_birth, 6 + rpois(n(), 3), rbinom(n(), 2, 0.6))) |>
    uncount(n) |>
    transmute(patient_id, service_date = draw_dates(conception + 42, pmax(outcome_date - 7, conception + 42)),
              setting = "Outpatient", dx_code = prenatal_code),
  preg_claims(lb, 0.07, "conception", 170:200, "O24.419"),
  preg_claims(lb, 0.06, "conception", 200:260, "O13.9"),
  preg_claims(lb, 0.03, "conception", 42:100, "O21.0"),
  preg_claims(lb, 0.10, "conception", 42:240, "Z33.1", "Emergency"),
  preg_claims(lb, 1, "outcome_date", 0, ifelse(lb$cesarean, "O82", "O80"), "Inpatient"),
  preg_claims(lb, 1, "outcome_date", 0, "Z37.0", "Inpatient"),
  preg_claims(lb, 0.60, "outcome_date", 28:56, "Z39.2"),
  preg_claims(loss, 1, "outcome_date", 0, "O03.9", draw_values(nrow(loss), c("Outpatient", "Emergency"), c(0.7, 0.3)))
)

proc_preg <- bind_rows(
  preg |>
    mutate(n = ifelse(live_birth, 1 + rbinom(n(), 2, 0.5), 1)) |>
    uncount(n) |>
    transmute(patient_id, service_date = draw_dates(conception + 49, pmax(outcome_date - 14, conception + 49)),
              procedure = "Obstetric ultrasound", setting = "Outpatient"),
  tibble(patient_id = lb$patient_id, service_date = lb$outcome_date,
         procedure = ifelse(lb$cesarean, "Cesarean delivery", "Vaginal delivery"), setting = "Inpatient")
)

# A few men carry a miscoded prenatal claim
dx_preg_miscoded <- pop |>
  filter(sex == "M", age_mid >= 18, age_mid <= 60, runif(n()) < 0.0002) |>
  transmute(patient_id, service_date = draw_dates(enroll_start, enroll_end), setting = "Outpatient", dx_code = "Z34.90")

# Contraception before conception. Most women who used a method stopped some
# months before conceiving; a smaller group conceived while a fill still
# covered the conception date (method failure). Younger women fail more often.
cx_status <- ifelse(
  runif(n_preg) < ifelse(preg$age < 25, 0.08, 0.05), "failure",
  ifelse(runif(n_preg) < 0.42, "stopped", "none")
)
cx_method <- ifelse(
  cx_status == "failure",
  draw_values(n_preg, c("Combined pill", "Vaginal ring", "Progestin-only pill", "Injection"), c(0.58, 0.16, 0.14, 0.12)),
  draw_values(n_preg, c("Combined pill", "Vaginal ring", "Progestin-only pill", "Injection"), c(0.62, 0.12, 0.08, 0.18))
)

cx_users <- preg |>
  mutate(method = cx_method, status = cx_status) |>
  filter(status != "none") |>
  mutate(drug_name = vapply(method, function(m) sample(drugs$drug_name[drugs$contraceptive_method %in% m], 1), "")) |>
  left_join(select(drugs, drug_name, drug_class, days_supply), by = "drug_name") |>
  mutate(
    last_fill = if_else(status == "failure",
                        conception - floor(runif(n()) * days_supply),
                        conception - days_supply - sample(30:270, n(), replace = TRUE)),
    n_fills = ifelse(status == "failure", 2 + rgeom(n(), 0.15), 1 + rgeom(n(), 0.2))
  )

rx_cx <- cx_users |>
  filter(patient_id %in% rx_patients) |>
  uncount(n_fills, .id = "k") |>
  group_by(patient_id, conception) |>
  mutate(fill_date = last_fill - cumsum(lag(days_supply + sample(0:5, n(), replace = TRUE), default = 0))) |>
  ungroup() |>
  transmute(patient_id, fill_date, drug_name, drug_class, days_supply)

dx_cx <- cx_users |>
  filter(method %in% c("Combined pill", "Vaginal ring"), runif(n()) < 0.4) |>
  transmute(patient_id, service_date = last_fill - (n_fills - 1) * days_supply, setting = "Outpatient",
            dx_code = ifelse(method == "Vaginal ring", "Z30.015", "Z30.011"))

# Background claims -----------------------------------------------------------

# Routine diagnoses for everyone: ~3 claim lines per enrolled year. The child
# group mixes boys and girls, so female codes are dropped for boys, and
# reproductive-age codes for children under 12.
female_codes <- bg_codes$dx_code[bg_codes$profile %in% c("female", "f_adult", "f_older")]
f_adult_codes <- bg_codes$dx_code[bg_codes$profile == "f_adult"]

dx_background <- pop |>
  mutate(n = rpois(n(), 3 * years_enrolled)) |>
  uncount(n) |>
  group_by(demo_group) |>
  mutate(dx_code = sample(bg_codes$dx_code, n(), replace = TRUE, prob = bg_codes[[cur_group()$demo_group]])) |>
  ungroup() |>
  mutate(service_date = draw_dates(enroll_start, enroll_end)) |>
  filter(
    !(sex == "M" & dx_code %in% female_codes),
    !(dx_code %in% f_adult_codes & year(service_date) - birth_year < 12)
  ) |>
  transmute(
    patient_id,
    service_date,
    setting = draw_values(n(), c("Outpatient", "Emergency", "Inpatient"), c(0.92, 0.06, 0.02)),
    dx_code
  )

# Chronic medications (refilled) by demographic group
chronic_prob <- tribble(
  ~drug_name,                         ~child, ~f_adult, ~f_older, ~m_adult, ~m_older,
  "lisinopril",                       0,      0.04,     0.22,     0.06,     0.26,
  "atorvastatin",                     0,      0.03,     0.22,     0.05,     0.26,
  "metformin",                        0,      0.02,     0.09,     0.03,     0.11,
  "levothyroxine",                    0.005,  0.05,     0.12,     0.01,     0.03,
  "sertraline",                       0.02,   0.09,     0.07,     0.05,     0.04,
  "albuterol inhaler",                0.08,   0.05,     0.05,     0.04,     0.04,
  "omeprazole",                       0.01,   0.05,     0.10,     0.05,     0.10,
  "ethinyl estradiol/norethindrone",  0.02,   0.11,     0,        0,        0,
  "ethinyl estradiol/levonorgestrel", 0.02,   0.11,     0,        0,        0,
  "etonogestrel/ethinyl estradiol vaginal ring", 0, 0.03,  0,        0,        0,
  "norethindrone 0.35 mg",            0,      0.02,     0,        0,        0
)

# Contraceptives only go to girls and women aged 13 and over
rx_chronic <- pop |>
  select(patient_id, sex, birth_year, demo_group, enroll_start, enroll_end) |>
  crossing(select(chronic_prob, drug_name)) |>
  left_join(pivot_longer(chronic_prob, -drug_name, names_to = "demo_group", values_to = "p"), by = c("drug_name", "demo_group")) |>
  filter(runif(n()) < p) |>
  mutate(first_fill = draw_dates(enroll_start, enroll_end)) |>
  filter(!drug_name %in% contraceptive_drugs | (sex == "F" & year(first_fill) - birth_year >= 13)) |>
  select(patient_id, drug_name, first_fill) |>
  expand_fills()

# Acute medications: ~0.8 single fills per enrolled year
acute_drugs <- c("amoxicillin", "azithromycin", "ibuprofen", "naproxen", "cyclobenzaprine",
                 "prednisone", "hydrocodone/acetaminophen")
rx_acute <- pop |>
  mutate(n = rpois(n(), 0.8 * years_enrolled)) |>
  uncount(n) |>
  transmute(
    patient_id,
    drug_name = draw_values(n(), acute_drugs, c(0.28, 0.20, 0.14, 0.10, 0.10, 0.12, 0.06)),
    first_fill = draw_dates(enroll_start, enroll_end)
  ) |>
  expand_fills()

# Routine procedures: rate per enrolled year, by demographic group
proc_rates <- tribble(
  ~procedure,          ~child, ~f_adult, ~f_older, ~m_adult, ~m_older,
  "Mammogram",         0,      0.05,     0.45,     0,        0,
  "Colonoscopy",       0,      0.01,     0.07,     0.01,     0.07,
  "Chest X-ray",       0.03,   0.04,     0.08,     0.04,     0.09,
  "Pelvic ultrasound", 0,      0.03,     0.03,     0,        0
)

proc_background <- pop |>
  select(patient_id, demo_group, years_enrolled, enroll_start, enroll_end) |>
  crossing(select(proc_rates, procedure)) |>
  left_join(pivot_longer(proc_rates, -procedure, names_to = "demo_group", values_to = "rate"), by = c("procedure", "demo_group")) |>
  mutate(n = rpois(n(), rate * years_enrolled)) |>
  uncount(n) |>
  transmute(patient_id, service_date = draw_dates(enroll_start, enroll_end), procedure, setting = "Outpatient")

# Assemble --------------------------------------------------------------------

diagnoses <- bind_rows(dx_index, dx_followup, dx_comorbid, dx_miscoded, dx_lookalike,
                       dx_preg, dx_preg_miscoded, dx_cx, dx_background) |>
  keep_enrolled("service_date") |>
  arrange(patient_id, service_date, dx_code)

procedures <- bind_rows(proc_cases, proc_lookalike, proc_preg, proc_background) |>
  keep_enrolled("service_date") |>
  arrange(patient_id, service_date)

# No contraceptive fills while pregnant: drop routine fills from just after
# conception to a month after the outcome
pregnant_spells <- transmute(preg, patient_id, from = conception, to = outcome_date + 30)

pregnant_cx_fills <- bind_rows(rx_cases, rx_lookalike, rx_chronic) |>
  filter(drug_name %in% contraceptive_drugs) |>
  semi_join(pregnant_spells, join_by(patient_id, fill_date > from, fill_date <= to))

prescriptions <- bind_rows(rx_cases, rx_lookalike, rx_cx, rx_chronic, rx_acute) |>
  filter(fill_date <= window_end) |>
  anti_join(pregnant_cx_fills, by = c("patient_id", "fill_date", "drug_name")) |>
  keep_enrolled("fill_date") |>
  arrange(patient_id, fill_date, drug_name)

# Write -----------------------------------------------------------------------

tables <- list(
  patients = arrange(patients, patient_id),
  enrollment = enrollment,
  diagnoses = diagnoses,
  procedures = procedures,
  prescriptions = prescriptions,
  dx_codes = dx_codes,
  drugs = select(drugs, drug_name, drug_class, contraceptive_method)
)

dir.create(dirname(db_path), showWarnings = FALSE)
unlink(db_path)
drv <- duckdb::duckdb(db_path)
con <- dbConnect(drv)
for (tbl in names(tables)) {
  dbWriteTable(con, tbl, tables[[tbl]])
}
# Release the file so the app can open it read-only in the same R session
dbDisconnect(con)
duckdb::duckdb_shutdown(drv)

message("Wrote ", db_path, " (", round(file.size(db_path) / 1e6), " MB):")
for (tbl in names(tables)) {
  message(sprintf("  %-14s %12s", tbl, format(nrow(tables[[tbl]]), big.mark = ",")))
}
