# M&E charts, in the report's chart style (R/shared/plot-theme.R).

# Quarter labels on two lines ("Q1" over "2025"), so many quarters fit a narrow chart
me_quarter_axis <- function(x) sub(" ", "\n", x)

# Members per quarter (solid) and the projection (dashed, on a shaded "Projection" zone). Every
# point carries its value, so the chart has no y-axis labels or title: it then starts at the same
# left edge as the text above it in the KPI panel.
me_plot_growth <- function(growth, projection) {
  actual <- growth %>% filter(!is.na(members)) %>% select(quarter, members)
  proj   <- if (is.null(projection)) NULL else
    bind_rows(slice_tail(actual, n = 1) %>% rename(value = members),
              projection %>% select(quarter, value = projected))
  lv <- c(actual$quarter, if (!is.null(proj)) proj$quarter[-1])
  actual <- mutate(actual, quarter = factor(quarter, levels = lv))

  p <- ggplot(actual, aes(quarter, members, group = 1))
  if (!is.null(proj)) {
    proj <- mutate(proj, quarter = factor(quarter, levels = lv))
    start <- nrow(actual) + 0.5
    p <- p +
      annotate("rect", xmin = start, xmax = length(lv) + 0.5, ymin = -Inf, ymax = Inf,
               fill = collab$bg_weaker) +
      annotate("text", x = (start + length(lv) + 0.5) / 2, y = Inf, label = "Projection",
               vjust = 1.8, size = collab_size$label, color = collab$fg_weaker) +
      geom_line(data = proj, aes(y = value), color = collab$brand, linewidth = 1, linetype = "dashed") +
      geom_point(data = proj[-1, ], aes(y = value), color = collab$brand, fill = collab$bg,
                 shape = 21, size = 2.5, stroke = 1) +
      geom_text(data = proj[-1, ], aes(y = value, label = fmt_n(value)), vjust = -1,
                size = collab_size$label, color = collab$fg_weaker)
  }
  p +
    geom_line(color = collab$brand, linewidth = 1) +
    geom_point(color = collab$brand, size = 2.5) +
    geom_text(aes(label = fmt_n(members)), vjust = -1, size = collab_size$label,
              color = collab$fg_weaker) +
    scale_x_discrete(limits = lv, labels = me_quarter_axis, expand = expansion(add = 0.5)) +
    scale_y_continuous(expand = expansion(mult = c(0.1, 0.3))) +
    labs(x = NULL, y = NULL) +
    theme_collab_line() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5),
          axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.margin = margin(0, 0, 0, 0))
}

# One series per quarter as a labelled line (`data` has quarter and value), drawn like the growth
# chart: every point carries its value (formatted by `label`), so there are no y-axis labels and the
# chart lines up with the text above it. `target` draws a dashed line labelled `target_label`.
me_plot_line <- function(data, label = fmt_n, target = NULL, target_label = NULL) {
  d <- data %>% filter(!is.na(value)) %>%
    mutate(quarter = factor(quarter, levels = unique(quarter)))
  p <- ggplot(d, aes(quarter, value, group = 1))
  if (!is.null(target)) {
    p <- p +
      geom_hline(yintercept = target, linetype = "dashed", color = collab$fg_weaker) +
      annotate("text", x = nlevels(d$quarter) + 0.5, y = target, label = target_label,
               hjust = 1, vjust = -0.6, size = collab_size$label, color = collab$fg_weaker) +
      expand_limits(y = target)
  }
  p +
    geom_line(color = collab$brand, linewidth = 1) +
    geom_point(color = collab$brand, size = 2.5) +
    geom_text(aes(label = label(value)), vjust = -1, size = collab_size$label,
              color = collab$fg_weaker) +
    scale_x_discrete(limits = levels(d$quarter), labels = me_quarter_axis, expand = expansion(add = 0.5)) +
    scale_y_continuous(expand = expansion(mult = c(0.1, 0.3))) +
    labs(x = NULL, y = NULL) +
    theme_collab_line() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5),
          axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.margin = margin(0, 0, 0, 0))
}

# A count per quarter as bars (`data` has quarter and value), for flows such as visitors or events:
# each bar carries its value, so there are no y-axis labels, as in me_plot_line(). `quarters` fixes the
# axis (oldest first), so charts of one panel line up and bars keep one width; quarters without data
# stay empty.
me_plot_bars <- function(data, label = fmt_n, quarters = NULL) {
  d <- data %>% filter(!is.na(value), is.null(quarters) | quarter %in% quarters) %>%
    mutate(quarter = factor(quarter, levels = unique(quarter)))
  ggplot(d, aes(quarter, value)) +
    geom_col(fill = collab$brand, width = 0.6) +
    geom_text(aes(label = label(value)), vjust = -0.6, size = collab_size$label, color = collab$fg_weaker) +
    scale_x_discrete(limits = if (is.null(quarters)) levels(d$quarter) else quarters, labels = me_quarter_axis,
                     drop = FALSE, expand = expansion(add = 0.5)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(x = NULL, y = NULL) +
    theme_collab_line() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5),
          axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.margin = margin(0, 0, 0, 0))
}

# Share of located members per region in the latest quarter, with the minimum marked and labelled.
# Bars carry their share, so there are no x-axis labels.
me_plot_regions <- function(region_values, min_share = cfg$me_region_min_share) {
  latest <- region_values %>% filter(quarter == last(unique(quarter))) %>% arrange(desc(share))
  latest <- mutate(latest, region = factor(region, levels = rev(region)))
  ggplot(latest, aes(share, region, fill = region)) +
    geom_col(width = 0.6) +
    geom_vline(xintercept = min_share, linetype = "dashed", color = collab$fg_weaker) +
    annotate("text", x = min_share, y = Inf, label = sprintf("%s minimum", fmt_pct(min_share, 0)),
             hjust = -0.08, vjust = 1.3, size = collab_size$label, color = collab$fg_weaker) +
    geom_text(aes(label = fmt_pct(share)), hjust = -0.15, size = collab_size$label,
              color = collab$fg_weaker) +
    scale_fill_manual(values = region_fill_values(levels(latest$region)), guide = "none") +
    scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.12))) +
    scale_y_discrete(expand = expansion(add = c(0.6, 1.2))) +
    labs(x = NULL, y = NULL) +
    theme_collab_hbar() +
    theme(axis.text.x = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.margin = margin(0, 0, 0, 0))
}

# Top n institutions of the latest quarter, in two columns (ranks 1-5 and 6-10, each with its own
# scale), with their members in each of the latest quarters: one bar per quarter, light to dark in
# time order, the count on the latest bar. A bar more than `cap_ratio` times the next largest in its
# column (in practice WHO) is shortened and marked "//"; its label keeps the full count. Names sit
# above their bars at the left edge.
me_plot_top_institutions <- function(values, n = cfg$me_top_institutions, quarters_shown = 4,
                                     reference = NULL, per_column = 5, cap_ratio = 1.6) {
  per_q <- me_institution_ranks(values, quarters_shown, reference)
  quarters <- unique(per_q$quarter)
  k_n <- length(quarters)
  top <- per_q %>% filter(quarter == last(quarters), rank <= n) %>% pull(institution)
  h <- 0.56 / k_n
  d <- per_q %>%
    filter(institution %in% top) %>%
    tidyr::complete(institution, quarter = quarters, fill = list(members = 0L)) %>%
    mutate(rank   = match(institution, top),
           column = sprintf("#%d\u2013%d", (ceiling(rank / per_column) - 1) * per_column + 1,
                            ceiling(rank / per_column) * per_column),
           pos    = per_column - (rank - 1) %% per_column,
           k      = match(quarter, quarters),
           ymax   = pos + 0.28 - (k - 1) * h,
           ymin   = ymax - h * 0.85,
           quarter = factor(quarter, levels = quarters)) %>%
    group_by(column) %>%
    mutate(biggest = institution[which.max(members)],
           cap = cap_ratio * max(c(members[institution != biggest], 1)),
           cap = ifelse(max(members) > cap, cap, Inf),
           shown = pmin(members, cap),
           broken = members > cap) %>%
    ungroup()
  names_d <- d %>% distinct(column, institution, pos)
  breaks_d <- d %>% filter(broken)
  latest_d <- d %>% filter(k == k_n)
  fills <- stats::setNames(utils::tail(collab_sequential, k_n), quarters)
  ggplot(d) +
    geom_rect(aes(xmin = 0, xmax = shown, ymin = ymin, ymax = ymax, fill = quarter)) +
    geom_text(data = breaks_d, aes(x = shown * 0.94, y = (ymin + ymax) / 2), label = "//",
              color = "white", fontface = "bold", size = collab_size$label * 0.8) +
    geom_text(data = latest_d, aes(x = shown, y = (ymin + ymax) / 2, label = fmt_n(members)),
              hjust = -0.15, size = collab_size$label * 0.9, color = collab$fg_weaker) +
    geom_text(data = names_d, aes(x = 0, y = pos + 0.33, label = institution),
              hjust = 0, vjust = 0, size = collab_size$label, color = collab$fg) +
    facet_wrap(~column, ncol = 2, scales = "free_x") +
    scale_fill_manual(values = fills, name = NULL) +
    scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
    scale_y_continuous(limits = c(0.55, per_column + 0.75), expand = expansion(0)) +
    labs(x = NULL, y = NULL) +
    theme_collab_hbar(legend = "top") +
    theme(axis.text = element_blank(),
          panel.grid.major.x = element_blank(),
          strip.text = element_text(hjust = 0, face = "bold", color = collab$brand_stronger,
                                    size = collab_size$text),
          panel.spacing.x = grid::unit(2, "lines"),
          legend.justification = "left",
          legend.location = "plot",
          plot.margin = margin(0, 0, 0, 0))
}

# One 100% bar per edition (latest on top), least favourable answer on the left, lightest. Shows how the
# split moves from one edition to the next. `fills`: colors from the least to the most favourable
# answer for three answers (two answers take the first and last); default the WHO sequential scale.
me_plot_survey_split <- function(split, fills = c(collab$seq1, collab$seq2, collab$seq3)) {
  lv <- levels(split$answer)
  fills <- stats::setNames(if (length(lv) == 2) fills[c(1, 3)] else fills, lv)
  split <- mutate(split, edition = factor(edition, levels = rev(unique(edition))))
  ggplot(split, aes(share, edition, fill = forcats::fct_rev(answer))) +
    geom_col(width = 0.6) +
    geom_text(aes(label = ifelse(share >= 7, fmt_pct(share, 0), "")),
              position = position_stack(vjust = 0.5), size = collab_size$label,
              color = label_color(fills[as.character(split$answer)])) +
    scale_fill_manual(values = fills, breaks = lv, name = NULL) +
    scale_x_continuous(expand = expansion(mult = c(0, 0))) +
    labs(x = NULL, y = NULL) +
    theme_collab_hbar(legend = "top") +
    theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank(),
          legend.justification = "left", plot.margin = margin(0, 0, 0, 0))
}
