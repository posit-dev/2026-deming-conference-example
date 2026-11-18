# Brand R helpers — logos and ggplot2 theming, all driven by _brand.yml
#
# Usage:
#   source("R/theme_brand.R")
#   brand_use_logos()                                     # once, before the UI
#   page_navbar(title = brand_logo("mark", class = "brand-navbar-logo"), ...)
#   ggplot(df, aes(x, y, colour = group)) + geom_line() +
#     scale_colour_brand() + theme_brand()

brand_path <- function() {
  candidates <- c("_brand.yml", "../_brand.yml", "../../_brand.yml")
  found <- candidates[file.exists(candidates)]
  if (!length(found)) stop("_brand.yml not found next to the app or in its parent folders.")
  found[1]
}

brand_info <- function(path = brand_path()) yaml::read_yaml(path)

brand_dataviz <- function(path = brand_path()) brand_info(path)$defaults$dataviz

# ---- Logos (Shiny) -----------------------------------------------------------
# Serves <_brand.yml folder>/www/logos at the URL prefix "logos/" (Shiny already
# does this for an app's own www/ folder; this also covers shared brand folders).
brand_use_logos <- function(path = brand_path()) {
  dir <- file.path(dirname(normalizePath(path)), "www", "logos")
  if (!dir.exists(dir)) stop("Logo folder not found: ", dir)
  shiny::addResourcePath("logos", dir)
  invisible(dir)
}

# <img> for a logo defined in _brand.yml, e.g. brand_logo("mark")
brand_logo <- function(name, ..., path = brand_path()) {
  brand <- brand_info(path)
  entry <- brand$logo$images[[name]]
  if (is.null(entry)) stop("No logo named '", name, "' in _brand.yml")
  file <- if (is.list(entry)) entry$path else entry
  alt <- if (is.list(entry) && !is.null(entry$alt)) entry$alt else brand$meta$name$full
  shiny::tags$img(src = paste0("logos/", basename(file)), alt = alt, ...)
}

# Mark + company name + tagline, for the footer
brand_lockup <- function(path = brand_path()) {
  meta <- brand_info(path)$meta
  shiny::div(
    class = "brand-lockup",
    brand_logo("mark", path = path),
    shiny::div(
      shiny::div(class = "brand-name", meta$name$full),
      if (!is.null(meta$tagline)) shiny::div(class = "brand-tagline", meta$tagline)
    )
  )
}

# Favicon <link> tag for the page <head>
brand_favicon <- function(path = brand_path()) {
  file <- basename(brand_info(path)$logo$images$favicon)
  shiny::tags$head(
    shiny::tags$link(rel = "icon", type = "image/svg+xml", href = paste0("logos/", file))
  )
}

# Copyright line
brand_legal <- function(year = format(Sys.Date(), "%Y"), path = brand_path()) {
  shiny::div(
    class = "brand-legal",
    shiny::div(sprintf("© %s %s. All rights reserved.", year, brand_info(path)$meta$name$full)),
    shiny::div("Fictitious company for demonstration purposes.")
  )
}

# Series order from _brand.yml, then 50% tints of the same order for series 7-12.
brand_categorical <- function(n = NULL, viz = brand_dataviz()) {
  cols <- c(unlist(viz$categorical), unlist(viz$`categorical-extended`))
  if (is.null(n)) return(cols)
  if (n > length(cols)) stop("Brand palette supports up to ", length(cols), " series.")
  cols[seq_len(n)]
}

scale_colour_brand <- function(..., viz = brand_dataviz()) {
  ggplot2::discrete_scale("colour", palette = function(n) brand_categorical(n, viz), ...)
}
scale_color_brand <- scale_colour_brand

scale_fill_brand <- function(..., viz = brand_dataviz()) {
  ggplot2::discrete_scale("fill", palette = function(n) brand_categorical(n, viz), ...)
}

theme_brand <- function(base_size = 13, viz = brand_dataviz()) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", colour = viz$title),
      plot.subtitle = ggplot2::element_text(colour = viz$`axis-text`),
      axis.text = ggplot2::element_text(colour = viz$`axis-text`),
      axis.title = ggplot2::element_text(colour = viz$`axis-text`),
      panel.grid.major = ggplot2::element_line(colour = viz$gridline, linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank()
    )
}
