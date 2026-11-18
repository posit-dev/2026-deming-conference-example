# A chat tool that sets the cohort sidebar on the Feasibility tab, so the
# criteria the chat applies show up in the controls instead of hiding inside
# a SQL filter. querychat's own filter tool handles anything else.

month_choices <- c(0, 6, 12, 24)

cohort_tool <- function(set_inputs) {
  all_exposures <- unique(unlist(lapply(populations, \(p) names(p$exposures))))
  all_dims <- unique(unlist(lapply(names(populations), population_dims)))

  ellmer::tool(
    function(population = NULL, female_only = NULL, age_min = NULL, age_max = NULL,
             year_min = NULL, year_max = NULL, min_claims = NULL, pre_months = NULL,
             post_months = NULL, rx_coverage = NULL, exposure = NULL,
             dx_include = NULL, dx_include_mode = NULL, dx_exclude = NULL, dx_window = NULL,
             row_dim = NULL, col_dim = NULL, min_cell = NULL) {
      set_inputs(Filter(Negate(is.null), as.list(environment())))
    },
    name = "set_cohort_definition",
    description = paste(
      "Set the cohort sidebar on the dashboard. Use this for every criterion the sidebar controls,",
      "instead of putting it in a filter query. Pass only the settings to change; leave the rest null.",
      "The dashboard recalculates after the call."
    ),
    arguments = list(
      population = ellmer::type_enum(names(populations), "Study population (candidates.population).", required = FALSE),
      female_only = ellmer::type_boolean("Keep women only.", required = FALSE),
      age_min = ellmer::type_integer("Minimum age at index (13-60).", required = FALSE),
      age_max = ellmer::type_integer("Maximum age at index (13-60).", required = FALSE),
      year_min = ellmer::type_integer("First index year.", required = FALSE),
      year_max = ellmer::type_integer("Last index year.", required = FALSE),
      min_claims = ellmer::type_integer("Minimum qualifying claims (endometriosis or pregnancy claims), 1-3.", required = FALSE),
      pre_months = ellmer::type_integer("Months of continuous enrollment before index: 0, 6, 12 or 24.", required = FALSE),
      post_months = ellmer::type_integer("Months of continuous enrollment after index: 0, 6, 12 or 24.", required = FALSE),
      rx_coverage = ellmer::type_boolean("Require pharmacy coverage.", required = FALSE),
      exposure = ellmer::type_enum(
        c("Not required", all_exposures),
        paste("Endometriosis: treatment class filled on or after index.",
              "Pregnancy: contraceptive filled in the 12 months before the pregnancy start,",
              "or 'Conceived on a contraceptive'."),
        required = FALSE
      ),
      dx_include = ellmer::type_array(ellmer::type_string(), "ICD-10 codes from dx_codes, or 3-character groups like 'G43*'. Replaces the current list; [] clears it.", required = FALSE),
      dx_include_mode = ellmer::type_enum(c("any", "all"), "Whether patients need any or all of dx_include.", required = FALSE),
      dx_exclude = ellmer::type_array(ellmer::type_string(), "Codes or groups to exclude. Replaces the current list; [] clears it.", required = FALSE),
      dx_window = ellmer::type_enum(unname(dx_windows), "Time window for the diagnosis criteria, relative to index.", required = FALSE),
      row_dim = ellmer::type_enum(all_dims, "Subgroup rows (a candidates column).", required = FALSE),
      col_dim = ellmer::type_enum(c("none", all_dims), "Subgroup columns.", required = FALSE),
      min_cell = ellmer::type_integer("Minimum patients per subgroup.", required = FALSE)
    )
  )
}

# Apply the tool's arguments to the sidebar and describe what changed. Inputs
# whose choices depend on the population go through `pending` when the
# population changes (see the population observer in app.R).
set_cohort_inputs <- function(args, input, session, pending, dx_codes, year_range) {
  current <- shiny::isolate(shiny::reactiveValuesToList(input))
  pop <- args$population %||% current$population
  spec <- populations[[pop]]
  changed <- character()
  problems <- character()
  # The full sidebar after this call, returned so the model can match it
  settings <- current[c("population", "female_only", "age", "years", "min_claims", "pre_months", "post_months",
                        "rx_coverage", "treatment", "dx_include", "dx_include_mode", "dx_exclude", "dx_window",
                        "row_dim", "col_dim", "min_cell")]
  note <- function(name, value) {
    changed <<- c(changed, sprintf("%s = %s", name, paste(value, collapse = ", ")))
    settings[[name]] <<- value
  }
  if (pop != current$population) {
    settings$treatment <- spec$default_exposure
    settings$row_dim <- spec$default_dims[1]
    settings$col_dim <- spec$default_dims[2]
  }

  # Population-dependent choices
  dependent <- list()
  if (!is.null(args$exposure)) {
    value <- if (args$exposure == "Not required") "Any" else args$exposure
    if (value %in% exposure_choices(pop)) {
      dependent$treatment <- value
    } else {
      problems <- c(problems, sprintf("Exposure '%s' doesn't apply to the %s population. Options: %s.",
                                      args$exposure, spec$label, paste(names(spec$exposures), collapse = "; ")))
    }
  }
  for (dim in c("row_dim", "col_dim")) {
    value <- args[[dim]]
    if (is.null(value)) next
    if (dim == "col_dim" && value == "none") value <- ""
    if (value == "" || value %in% population_dims(pop)) {
      dependent[[dim]] <- value
    } else {
      problems <- c(problems, sprintf("Subgroup '%s' doesn't apply to the %s population.", value, spec$label))
    }
  }

  if (pop != current$population) {
    pending(dependent)
    shiny::updateSelectInput(session, "population", selected = pop)
    note("population", pop)
  } else {
    if (!is.null(dependent$treatment)) shiny::updateSelectInput(session, "treatment", selected = dependent$treatment)
    if (!is.null(dependent$row_dim)) shiny::updateSelectInput(session, "row_dim", selected = dependent$row_dim)
    if (!is.null(dependent$col_dim)) shiny::updateSelectInput(session, "col_dim", selected = dependent$col_dim)
  }
  for (name in names(dependent)) note(name, dependent[[name]])

  # Everything else
  if (!is.null(args$female_only)) {
    bslib::update_switch("female_only", value = args$female_only, session = session)
    note("female_only", args$female_only)
  }
  if (!is.null(args$age_min) || !is.null(args$age_max)) {
    age <- pmin(pmax(c(args$age_min %||% current$age[1], args$age_max %||% current$age[2]), 13), 60)
    shiny::updateSliderInput(session, "age", value = age)
    note("age", age)
  }
  if (!is.null(args$year_min) || !is.null(args$year_max)) {
    years <- pmin(pmax(c(args$year_min %||% current$years[1], args$year_max %||% current$years[2]), year_range[1]), year_range[2])
    shiny::updateSliderInput(session, "years", value = years)
    note("years", years)
  }
  if (!is.null(args$min_claims)) {
    value <- min(max(args$min_claims, 1), 3)
    shiny::updateRadioButtons(session, "min_claims", selected = value)
    note("min_claims", value)
  }
  for (name in c("pre_months", "post_months")) {
    if (is.null(args[[name]])) next
    value <- month_choices[which.min(abs(month_choices - args[[name]]))]
    if (value != args[[name]]) problems <- c(problems, sprintf("%s rounded to %d (options: 0, 6, 12, 24).", name, value))
    shiny::updateSelectInput(session, name, selected = value)
    note(name, value)
  }
  if (!is.null(args$rx_coverage)) {
    bslib::update_switch("rx_coverage", value = args$rx_coverage, session = session)
    note("rx_coverage", args$rx_coverage)
  }
  valid_codes <- unlist(dx_code_choices(dx_codes), use.names = FALSE)
  for (name in c("dx_include", "dx_exclude")) {
    if (is.null(args[[name]])) next
    codes <- unlist(args[[name]])
    unknown <- setdiff(codes, valid_codes)
    if (length(unknown)) problems <- c(problems, sprintf("Not in dx_codes, skipped: %s.", paste(unknown, collapse = ", ")))
    codes <- intersect(codes, valid_codes)
    shiny::updateSelectizeInput(session, name, selected = codes)
    note(name, if (length(codes)) codes else "none")
  }
  if (!is.null(args$dx_include_mode)) {
    shiny::updateRadioButtons(session, "dx_include_mode", selected = args$dx_include_mode)
    note("dx_include_mode", args$dx_include_mode)
  }
  if (!is.null(args$dx_window)) {
    shiny::updateSelectInput(session, "dx_window", selected = args$dx_window)
    note("dx_window", args$dx_window)
  }
  if (!is.null(args$min_cell)) {
    shiny::updateNumericInput(session, "min_cell", value = max(1, args$min_cell))
    note("min_cell", max(1, args$min_cell))
  }

  settings <- Filter(\(x) length(x) && !identical(x, ""), settings)
  paste0(
    if (length(changed)) paste0("Sidebar updated: ", paste(changed, collapse = "; "), ".") else "Nothing changed.",
    if (length(problems)) paste0(" Problems: ", paste(problems, collapse = " ")) else "",
    " All sidebar settings now: ",
    paste(sprintf("%s = %s", names(settings), vapply(settings, \(x) paste(x, collapse = ", "), "")), collapse = "; "),
    ". treatment = Any means no exposure requirement."
  )
}
