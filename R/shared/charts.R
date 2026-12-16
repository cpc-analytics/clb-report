# Charts used on more than one page, in the report's chart style (R/shared/plot-theme.R).

# Values over time as lines. One series: `y` is a column name, drawn in brand blue. Several: `y` is
# a named vector, legend label = column (c(Topics = "Total_Topics", ...)), in brand, cat0, cat1
# order with the legend below. `pad_days` adds room on both sides of the date axis.
plot_trend <- function(df, x, y, title, subtitle, date_breaks = "2 months", pad_days = NULL) {
  labels <- if (is.null(names(y))) y else names(y)
  long <- df %>%
    filter(!is.na(.data[[x]])) %>%
    select(all_of(c(x, unname(y)))) %>%
    pivot_longer(-all_of(x), names_to = "column", values_to = "value") %>%
    mutate(series = factor(labels[match(column, y)], levels = labels))
  colors <- setNames(c(collab$brand, collab$cat0, collab$cat1)[seq_along(labels)], labels)

  ggplot(long, aes(x = .data[[x]], y = value, color = series)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(title = title, subtitle = subtitle, x = "", y = "") +
    scale_x_date(date_labels = "%b %Y", date_breaks = date_breaks,
                 expand = if (is.null(pad_days)) waiver() else expansion(add = pad_days)) +
    scale_color_manual(values = colors, breaks = labels) +
    theme_collab_line(if (length(labels) > 1) "bottom" else "none")
}

# One bar split into shares that add up to 100%. `value` is a percent (0 to 100); `fills` gives a
# colour per category. Labels are white or dark, whichever reads on the fill.
plot_share_bar <- function(df, category, value, fills, title, subtitle) {
  ggplot(df, aes(x = 1, y = .data[[value]], fill = .data[[category]])) +
    geom_col(width = 0.3, color = "white") +
    coord_flip() +
    geom_text(aes(label = paste0(round(.data[[value]], 1), "%"), group = .data[[category]],
                  color = label_color(fills[as.character(.data[[category]])])),
              position = position_stack(vjust = 0.5), size = collab_size$label) +
    scale_color_identity() +
    scale_y_continuous(expand = c(0, 0), limits = c(0, 100),
                       labels = scales::percent_format(scale = 1)) +
    scale_fill_manual(values = fills) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL, fill = "") +
    guides(fill = guide_legend(reverse = TRUE)) +
    theme_collab_bar()
}
