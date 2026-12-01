# RWE feasibility explorer
#
# Is there enough real-world data, in the right subgroups, to support the
# study we want to design? Pick a study population (endometriosis or
# pregnancy), define a cohort, then see how many patients land in each
# subgroup and which fall below a minimum cell size.
#
# Data: synthetic claims in app/data/rwe.duckdb (see ../data/README.md). Override the
# location with the RWE_DB_PATH environment variable.
# Chat: querychat over the candidate table, using Anthropic. Enabled
# when ANTHROPIC_API_KEY is set (see R/llm.R). The chat can also set the
# sidebar controls (see R/chat_tools.R).
#
# Run:  shiny::runApp("app")

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(ggplot2)
library(reactable)
library(querychat)
# bs_theme(brand = TRUE) loads brand.yml dynamically; this call lets Publisher
# detect the dependency
library(brand.yml)

source("R/theme_brand.R")
source("R/cohort.R")
source("R/llm.R")
source("R/chat_tools.R")
source("R/plots.R")

brand_use_logos()
viz <- brand_dataviz()
pal <- brand_info()$color$palette

# Data ------------------------------------------------------------------------

db_path <- Sys.getenv("RWE_DB_PATH", "data/rwe.duckdb")
db_drv <- duckdb::duckdb(db_path, read_only = TRUE)
con <- DBI::dbConnect(db_drv)
candidates <- load_candidates(con)
candidate_dx <- load_candidate_events(con, candidates, "diagnoses")
dx_codes <- load_dx_codes(con)
n_enrollees <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM patients")$n

# Kept open (read-only) for the data explorer tab
explore_tables <- c(
  patients = "One row per enrollee: demographics and plan.",
  enrollment = "Coverage spells. Some enrollees have a gap and so two rows.",
  diagnoses = "One row per diagnosis on a claim (ICD-10-CM).",
  procedures = "One row per procedure on a claim.",
  prescriptions = "One row per pharmacy fill.",
  dx_codes = "Lookup: ICD-10-CM code descriptions and categories.",
  drugs = "Lookup: drug names, therapeutic classes and contraceptive methods."
)
table_rows <- vapply(
  names(explore_tables),
  \(t) DBI::dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM", t))$n,
  numeric(1)
)
onStop(\() {
  DBI::dbDisconnect(con)
  duckdb::duckdb_shutdown(db_drv)
})

# Index years offered: the data window
year_range <- unlist(DBI::dbGetQuery(
  con,
  "SELECT year(MIN(start_date)) AS from_year, year(MAX(end_date)) AS to_year FROM enrollment"
))

# Chat ------------------------------------------------------------------------

# The chat gets its own in-memory database with the candidate table, their
# diagnosis claims and pharmacy fills, and the lookups, so filters can use
# code and drug subqueries.
chat_enabled <- nzchar(Sys.getenv("ANTHROPIC_API_KEY"))
qc <- if (chat_enabled) {
  chat_con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbWriteTable(chat_con, "candidates", candidates)
  DBI::dbWriteTable(chat_con, "diagnoses", candidate_dx)
  DBI::dbWriteTable(
    chat_con,
    "prescriptions",
    load_candidate_events(con, candidates, "prescriptions")
  )
  DBI::dbWriteTable(chat_con, "dx_codes", dx_codes)
  DBI::dbWriteTable(chat_con, "drugs", DBI::dbReadTable(con, "drugs"))

  qc <- QueryChat$new(
    chat_con,
    "candidates",
    client = rwe_chat_client(),
    greeting = "querychat/greeting.md",
    data_dict = "querychat/data_dict.yaml",
    extra_instructions = "querychat/extra_instructions.md",
    tools = c("filter", "query"),
    history = shinychat::history_options(store = "memory")
  )
  qc$add_tables(chat_con, c("diagnoses", "prescriptions", "dx_codes", "drugs"))
  qc
}

# UI --------------------------------------------------------------------------

cohort_sidebar <- sidebar(
  width = 320,
  accordion(
    open = c("Cohort definition", "Subgroups"),
    accordion_panel(
      "Cohort definition",
      icon = bs_icon("funnel"),
      selectInput(
        "population",
        "Study population",
        choices = population_choices
      ),
      input_switch("female_only", "Female only", value = TRUE),
      sliderInput("age", "Age at index", min = 13, max = 60, value = c(18, 50)),
      sliderInput(
        "years",
        "Index year",
        min = year_range[1],
        max = year_range[2],
        value = year_range,
        step = 1,
        sep = ""
      ),
      radioButtons(
        "min_claims",
        "Minimum endometriosis claims",
        choices = 1:3,
        selected = 2,
        inline = TRUE
      ),
      selectInput(
        "pre_months",
        "Enrolled before index (months)",
        choices = c(0, 6, 12, 24),
        selected = 12
      ),
      selectInput(
        "post_months",
        "Enrolled after index (months)",
        choices = c(0, 6, 12, 24),
        selected = 12
      ),
      input_switch("rx_coverage", "Require pharmacy coverage", value = TRUE)
    ),
    accordion_panel(
      "Diagnosis criteria",
      icon = bs_icon("clipboard2-pulse"),
      selectizeInput(
        "dx_include",
        "Include patients with",
        choices = dx_code_choices(dx_codes),
        multiple = TRUE,
        options = list(placeholder = "Search ICD-10 codes, e.g. G43")
      ),
      radioButtons(
        "dx_include_mode",
        NULL,
        inline = TRUE,
        choices = c("Any of these" = "any", "All of these" = "all")
      ),
      selectizeInput(
        "dx_exclude",
        "Exclude patients with",
        choices = dx_code_choices(dx_codes),
        multiple = TRUE,
        options = list(placeholder = "Search ICD-10 codes")
      ),
      selectInput(
        "dx_window",
        "Diagnosis window",
        choices = dx_windows,
        selected = "baseline"
      ),
      helpText(
        "Pick a code group (e.g. G43*) to match every code that starts with it."
      )
    ),
    accordion_panel(
      "Subgroups",
      icon = bs_icon("grid-3x3"),
      selectInput(
        "treatment",
        populations$endometriosis$exposure_label,
        choices = exposure_choices("endometriosis"),
        selected = populations$endometriosis$default_exposure
      ),
      selectInput(
        "row_dim",
        "Rows",
        choices = population_dims("endometriosis"),
        selected = "age_band"
      ),
      selectInput(
        "col_dim",
        "Columns",
        choices = c("None" = "", population_dims("endometriosis")),
        selected = "region"
      ),
      numericInput(
        "min_cell",
        "Minimum patients per subgroup",
        value = 30,
        min = 1,
        step = 5
      )
    )
  )
)

feasibility_body <- layout_sidebar(
  sidebar = cohort_sidebar,
  uiOutput("chat_filter_note"),
  layout_column_wrap(
    width = "220px",
    fill = FALSE,
    value_box(
      "Patients in cohort",
      textOutput("kpi_cohort"),
      showcase = bs_icon("people"),
      showcase_layout = "top right",
      theme = "primary"
    ),
    value_box(
      "Subgroups meeting minimum",
      textOutput("kpi_cells"),
      showcase = bs_icon("check2-square"),
      showcase_layout = "top right",
      theme = "secondary"
    ),
    value_box(
      "Smallest subgroup",
      textOutput("kpi_smallest"),
      showcase = bs_icon("arrows-angle-contract"),
      showcase_layout = "top right",
      theme = value_box_theme(bg = pal$white, fg = pal$ink)
    )
  ),
  layout_columns(
    col_widths = c(5, 7),
    card(
      full_screen = TRUE,
      card_header("Cohort attrition"),
      plotOutput("attrition_plot"),
      card_footer(class = "small", textOutput("attrition_note", inline = TRUE))
    ),
    card(
      full_screen = TRUE,
      card_header("Patients per subgroup"),
      plotOutput("subgroup_plot"),
      card_footer(class = "small", textOutput("subgroup_note", inline = TRUE))
    )
  ),
  card(
    card_header("Subgroup table"),
    reactableOutput("subgroup_table")
  )
)

# The chat sits in a right-hand sidebar around the dashboard when enabled
feasibility_tab <- nav_panel(
  "Feasibility",
  icon = bs_icon("clipboard-data"),
  class = "bslib-page-dashboard",
  if (chat_enabled) {
    layout_sidebar(
      sidebar = qc$sidebar(
        position = "right",
        width = 380,
        open = "open",
        title = "Ask the data"
      ),
      border = FALSE,
      feasibility_body
    )
  } else {
    feasibility_body
  }
)

explore_tab <- nav_panel(
  "Data explorer",
  icon = bs_icon("table"),
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      selectInput("explore_table", "Table", choices = names(explore_tables)),
      textInput("explore_patient", "Patient ID", placeholder = "e.g. P1000037"),
      input_switch(
        "explore_cohort",
        "Only patients in the current cohort",
        value = FALSE
      ),
      selectInput(
        "explore_limit",
        "Rows to load",
        choices = c(100, 1000, 5000),
        selected = 1000
      ),
      helpText(
        "Large tables are read straight from the database, so only the rows shown are loaded. Patient filters don't apply to lookup tables."
      )
    ),
    card(
      full_screen = TRUE,
      card_header(textOutput("explore_title", inline = TRUE)),
      p(
        class = "small text-body-secondary mb-2",
        textOutput("explore_caption", inline = TRUE)
      ),
      reactableOutput("explore_data")
    )
  )
)

data_tab <- nav_panel(
  "About the data",
  icon = bs_icon("database"),
  card(
    card_header("Synthetic claims database"),
    p(
      "All data in this app is synthetic. It was simulated from hand-picked parameters and is not derived from any real patient records or licensed database."
    ),
    p(sprintf(
      "The database holds %s enrollees from 2018 to 2023. The app offers two study populations:",
      format(n_enrollees, big.mark = ",", scientific = FALSE)
    )),
    tags$ul(
      tags$li(
        strong("Endometriosis: "),
        sprintf(
          "%s patients with at least one ICD-10 N80 claim. Index date: first N80 claim. Treatment: any fill in the class on or after the index date.",
          format(sum(candidates$population == "endometriosis"), big.mark = ",")
        )
      ),
      tags$li(
        strong("Pregnancy: "),
        sprintf(
          "%s patients with a pregnancy claim (O codes, Z32.01, Z33.1, Z34, Z37). Index date: estimated start of the first observed pregnancy, 273 days before delivery, or 35 days before the first pregnancy claim when no delivery is seen. Contraceptive use: a fill in the 12 months before the index date; conceived on a contraceptive: a fill whose days' supply covers the index date.",
          format(sum(candidates$population == "pregnancy"), big.mark = ",")
        )
      )
    ),
    tags$ul(
      tags$li(
        strong("Baseline:"),
        " diagnoses in the 12 months up to and including the index date."
      ),
      tags$li(
        strong("Enrollment:"),
        " continuous coverage in the enrollment spell that contains the index date."
      )
    ),
    p(
      class = "small text-body-secondary",
      "The pregnancy start is an estimate, so a few women are misclassified around the conception date, as in real claims algorithms."
    )
  )
)

ui <- page_navbar(
  title = span(
    class = "d-inline-flex align-items-center",
    brand_logo("mark", class = "brand-navbar-logo"),
    span(class = "brand-wordmark", brand_info()$meta$name$short),
    span(class = "brand-app-title", "RWE feasibility")
  ),
  theme = bs_theme(brand = TRUE),
  header = brand_favicon(),
  footer = tags$footer(class = "brand-footer", brand_lockup(), brand_legal()),
  feasibility_tab,
  explore_tab,
  data_tab
)

# Server ----------------------------------------------------------------------

server <- function(input, output, session) {
  # Population-specific controls. When the chat switches population, the
  # exposure and subgroup choices it asked for wait in `pending` until the
  # population change reaches the server.
  pending <- reactiveVal(NULL)

  observeEvent(
    input$population,
    {
      spec <- populations[[input$population]]
      dims <- population_dims(input$population)
      want <- pending()
      pending(NULL)
      freezeReactiveValue(input, "treatment")
      freezeReactiveValue(input, "row_dim")
      freezeReactiveValue(input, "col_dim")
      updateSelectInput(
        session,
        "treatment",
        label = spec$exposure_label,
        choices = exposure_choices(input$population),
        selected = want$treatment %||% spec$default_exposure
      )
      updateSelectInput(
        session,
        "row_dim",
        choices = dims,
        selected = want$row_dim %||% spec$default_dims[1]
      )
      updateSelectInput(
        session,
        "col_dim",
        choices = c("None" = "", dims),
        selected = want$col_dim %||% spec$default_dims[2]
      )
      updateRadioButtons(
        session,
        "min_claims",
        label = paste("Minimum", spec$claims)
      )
    },
    ignoreInit = TRUE
  )

  qc_vals <- if (chat_enabled) {
    client <- rwe_chat_client()
    client$register_tool(cohort_tool(\(args) {
      set_cohort_inputs(args, input, session, pending, dx_codes, year_range)
    }))
    qc$server(client = client)
  }

  # Patients kept by the chat's current filter ("population patient_id"), or
  # NULL when there is none
  chat_filter <- reactive({
    if (
      is.null(qc_vals) || !nzchar(qc_vals$table("candidates")$sql() %||% "")
    ) {
      return(NULL)
    }
    df <- qc_vals$table("candidates")$df()
    list(
      ids = paste(df$population, df$patient_id),
      title = qc_vals$table("candidates")$title()
    )
  })

  output$chat_filter_note <- renderUI({
    if (!chat_enabled) {
      return(div(
        class = "alert alert-warning d-flex gap-2 align-items-start mb-3",
        bs_icon("exclamation-triangle"),
        div(
          strong("Chat is off. "),
          "Set ANTHROPIC_API_KEY in ~/.Renviron, then restart R and run the app again."
        )
      ))
    }
    req(chat_filter())
    # Collapsed by default: the title shows, the SQL opens on click
    div(
      class = "alert alert-info py-2 mb-3",
      tags$details(
        tags$summary(
          class = "small",
          bs_icon("chat-dots"),
          strong(" Chat filter: "),
          chat_filter()$title %||% "custom",
          span(class = "text-body-secondary", " (show SQL)")
        ),
        tags$pre(class = "small mb-0 mt-2", qc_vals$table("candidates")$sql())
      )
    )
  })

  pop_candidates <- reactive(candidates[
    candidates$population == input$population,
  ])
  pop_dx <- reactive(candidate_dx[
    candidate_dx$population == input$population,
  ])

  result <- reactive({
    apply_criteria(
      pop_candidates(),
      dx = pop_dx(),
      criteria = list(
        population = input$population,
        chat_ids = chat_filter()$ids,
        chat_title = chat_filter()$title,
        female_only = input$female_only,
        age = input$age,
        years = input$years,
        min_claims = as.integer(input$min_claims),
        pre_months = as.integer(input$pre_months),
        post_months = as.integer(input$post_months),
        rx_coverage = input$rx_coverage,
        treatment = input$treatment,
        dx_include = input$dx_include,
        dx_include_mode = input$dx_include_mode,
        dx_exclude = input$dx_exclude,
        dx_window = input$dx_window
      )
    )
  })

  dims <- reactive(population_dims(input$population))
  col_dim <- reactive({
    if (!input$col_dim %in% dims() || input$col_dim == input$row_dim) {
      NULL
    } else {
      input$col_dim
    }
  })

  counts <- reactive({
    req(input$row_dim %in% dims())
    min_cell <- max(1, input$min_cell %||% 1)
    subgroup_counts(result()$cohort, input$row_dim, col_dim()) |>
      mutate(meets_min = n >= min_cell)
  })

  dim_label <- function(col) names(dims())[dims() == col]

  # Value boxes
  output$kpi_cohort <- renderText(format(nrow(result()$cohort), big.mark = ","))
  output$kpi_cells <- renderText(sprintf(
    "%d of %d",
    sum(counts()$meets_min),
    nrow(counts())
  ))
  output$kpi_smallest <- renderText(
    if (nrow(counts())) format(min(counts()$n), big.mark = ",") else "-"
  )

  # Attrition: one bar per step, the final cohort highlighted
  output$attrition_plot <- renderPlot(
    attrition_chart(result()$attrition, viz),
    height = function() attrition_height(nrow(result()$attrition)),
    res = 96
  )

  output$attrition_note <- renderText({
    spec <- populations[[input$population]]
    sprintf(
      "Starts from %s patients with any %s claim, out of %s enrollees. Index date: %s.",
      format(nrow(pop_candidates()), big.mark = ","),
      tolower(spec$label),
      format(n_enrollees, big.mark = ",", scientific = FALSE),
      spec$index
    )
  })

  output$subgroup_plot <- renderPlot(
    {
      df <- counts()
      validate(need(nrow(df) > 0, "No patients meet the cohort definition."))
      subgroup_chart(
        df,
        input$row_dim,
        col_dim(),
        dim_label(input$row_dim),
        if (!is.null(col_dim())) dim_label(col_dim()),
        viz,
        pal
      )
    },
    res = 96
  )

  output$subgroup_note <- renderText(sprintf(
    "Blue cells have at least %s patients (darker = more). Light gray cells fall below that minimum.",
    input$min_cell
  ))

  # Data explorer: build a parameterized query with optional patient filters
  explore <- reactive({
    tbl <- input$explore_table
    req(tbl %in% names(explore_tables))
    by_patient <- tbl %in%
      c("patients", "enrollment", "diagnoses", "procedures", "prescriptions")
    where <- character()
    params <- list()

    patient <- trimws(input$explore_patient %||% "")
    if (by_patient && nzchar(patient)) {
      where <- c(where, "patient_id = ?")
      params <- c(params, patient)
    }
    if (by_patient && isTRUE(input$explore_cohort)) {
      ids_view <- paste0("cohort_ids_", gsub("[^A-Za-z0-9]", "", session$token))
      duckdb::duckdb_register(
        con,
        ids_view,
        data.frame(patient_id = result()$cohort$patient_id),
        overwrite = TRUE
      )
      where <- c(
        where,
        sprintf("patient_id IN (SELECT patient_id FROM %s)", ids_view)
      )
    }

    where_sql <- if (length(where)) {
      paste("WHERE", paste(where, collapse = " AND "))
    } else {
      ""
    }
    limit <- as.integer(input$explore_limit)
    list(
      table = tbl,
      matched = DBI::dbGetQuery(
        con,
        paste("SELECT COUNT(*) AS n FROM", tbl, where_sql),
        params = params
      )$n,
      data = DBI::dbGetQuery(
        con,
        sprintf(
          "SELECT * FROM %s %s ORDER BY 1 LIMIT %d",
          tbl,
          where_sql,
          limit
        ),
        params = params
      )
    )
  })

  output$explore_title <- renderText(input$explore_table)
  output$explore_caption <- renderText({
    x <- explore()
    sprintf(
      "%s Showing %s of %s matching rows (%s rows in the table).",
      explore_tables[[x$table]],
      format(nrow(x$data), big.mark = ","),
      format(x$matched, big.mark = ","),
      format(table_rows[[x$table]], big.mark = ",")
    )
  })
  output$explore_data <- renderReactable({
    reactable(
      explore()$data,
      filterable = TRUE,
      searchable = TRUE,
      compact = TRUE,
      striped = TRUE,
      defaultPageSize = 15,
      resizable = TRUE,
      wrap = FALSE,
      theme = reactableTheme(style = list(fontFamily = "inherit"))
    )
  })

  output$subgroup_table <- renderReactable({
    df <- counts() |>
      arrange(n) |>
      mutate(
        status = ifelse(meets_min, "✓ Meets minimum", "✗ Below minimum")
      ) |>
      select(-meets_min)
    labels <- setNames(
      as.list(vapply(c(input$row_dim, col_dim()), dim_label, "")),
      c(input$row_dim, col_dim())
    )
    columns <- c(
      lapply(labels, \(l) colDef(name = l)),
      list(
        n = colDef(name = "Patients", format = colFormat(separators = TRUE)),
        status = colDef(name = "Status")
      )
    )
    reactable(
      df,
      columns = columns,
      compact = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      theme = reactableTheme(style = list(fontFamily = "inherit"))
    )
  })
}

shinyApp(ui, server)
