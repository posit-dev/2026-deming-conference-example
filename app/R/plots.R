# Charts for the feasibility dashboard. Text sizes are set in points so labels
# and values stay in proportion with the axis text from theme_brand().

label_pt <- 10
value_pt <- 9

# Height in pixels for the attrition chart, so each step gets the same room
attrition_height <- function(n_steps) 24 + 46 * n_steps

# Attrition: one bar per step with the step name above it and the count and
# share of the starting population at the end. The final cohort is highlighted.
attrition_chart <- function(att, viz = brand_dataviz()) {
  att <- att |>
    dplyr::mutate(
      pos = rev(dplyr::row_number()),
      share = n / dplyr::first(n),
      value = sprintf("%s  ·  %s", format(n, big.mark = ",", trim = TRUE),
                      ifelse(share > 0 & share < 0.01, "<1%", scales::percent(share, accuracy = 1))),
      final = dplyr::row_number() == dplyr::n()
    )

  ggplot2::ggplot(att, ggplot2::aes(y = pos)) +
    ggplot2::geom_col(ggplot2::aes(x = n, fill = final), width = 0.36, orientation = "y") +
    ggplot2::geom_text(ggplot2::aes(x = 0, y = pos + 0.26, label = step),
                       hjust = 0, vjust = 0, size = label_pt, size.unit = "pt", colour = viz$title) +
    ggplot2::geom_text(ggplot2::aes(x = n, label = value),
                       hjust = 0, nudge_x = max(att$n) * 0.015,
                       size = value_pt, size.unit = "pt", colour = viz$`axis-text`) +
    ggplot2::scale_fill_manual(values = c(`FALSE` = viz$context, `TRUE` = viz$highlight), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.3))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = c(0.35, 0.75))) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_brand(base_size = 11) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(4, 8, 4, 4)
    )
}

# Subgroup heatmap: cells at or above the minimum are shaded by size (darker
# = more patients); cells below it stay near-white so the two never blur
subgroup_chart <- function(df, row, col = NULL, row_label, col_label = NULL,
                           viz = brand_dataviz(), pal = brand_info()$color$palette) {
  df$x <- if (is.null(col)) factor("All patients") else df[[col]]
  df$y <- factor(df[[row]], levels = rev(levels(df[[row]])))
  df$fill_n <- ifelse(df$meets_min, df$n, NA)
  fill_range <- suppressWarnings(range(df$fill_n, na.rm = TRUE))
  dark_cell <- df$meets_min & (df$n - fill_range[1]) >= 0.4 * diff(fill_range)

  ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill_n), colour = pal$white, linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = format(n, big.mark = ",", trim = TRUE)),
                       size = label_pt, size.unit = "pt",
                       colour = ifelse(dark_cell, pal$white, ifelse(df$meets_min, viz$title, viz$`axis-text`)),
                       fontface = ifelse(df$meets_min, "bold", "plain")) +
    ggplot2::scale_fill_gradientn(colours = viz$`sequential-secondary`[2:5], na.value = pal$`slate-05`, guide = "none") +
    ggplot2::scale_x_discrete(position = "top", labels = scales::label_wrap(14)) +
    ggplot2::labs(x = col_label, y = row_label) +
    theme_brand(base_size = 11) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = label_pt),
      axis.title = ggplot2::element_text(size = label_pt, face = "bold"),
      axis.title.x.top = ggplot2::element_text(margin = ggplot2::margin(b = 6))
    )
}
