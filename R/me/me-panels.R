# M&E page: summary tiles, KPI panels (one row of cells per KPI), source lines, the page header and
# the formatting they share.

# Tables return a data frame of strings for kable_collab(); "—" marks a value not measured.

me_dash <- function(x, f) ifelse(is.na(x), "\u2014", f(x))

# Count with an explicit plus sign: "+100", "0", "-5"
me_signed <- function(x) ifelse(x > 0, paste0("+", fmt_n(x)), fmt_n(x))

# Change between two percentages, in percentage points: "+3.8 points"
me_points <- function(x, digits = 1) {
  x <- round(x, digits)
  x[!is.na(x) & x == 0] <- 0                                       # no "-0.0"
  paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = digits),
         ifelse(digits == 0 & abs(x) == 1, " point", " points"))
}

# A metric as shown in the summary tiles: its spec, the latest value, a short unit, and a status
# with a tone (good, bad or neutral)
me_metric <- function(spec, value = "\u2014", unit = NULL,
                      status = "Awaiting data", tone = "neutral", pending = TRUE) {
  c(spec, list(value = value, unit = unit, status = status, tone = tone, pending = pending))
}

# Short data source of a metric for the page and the Excel ("Discourse"), or the older `mechanism`
me_spec_source <- function(spec) {
  if (!is.null(spec$source_label)) spec$source_label else if (!is.null(spec$source)) spec$source else spec$mechanism
}

me_metric_growth <- function(growth, projection) {
  row <- growth %>% filter(!is.na(members)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(me_metric(me_specs$growth, status = "No data yet"))
  rate <- row$cqgr_n
  st <- me_target_status(rate * 100, me_target_for(me_specs$growth, row$quarter))
  me_metric(
    me_specs$growth,
    value   = if (is.na(rate)) "\u2014" else fmt_change(rate * 100, 1),
    unit    = sprintf("average growth per quarter in the last %d quarters", cfg$me_cqgr_quarters),
    status  = if (is.na(rate)) "Not enough history" else st$status,
    tone    = if (is.na(rate)) "neutral" else st$tone,
    pending = FALSE)
}

me_metric_institutions <- function(values) {
  values <- me_add_affiliated(values)
  row <- values %>% filter(!is.na(institutions_affiliated)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(me_metric(me_specs$institutions, status = "No data yet"))
  st <- me_target_status(row$institutions_affiliated, me_target_for(me_specs$institutions, row$quarter))
  me_metric(
    me_specs$institutions,
    value   = fmt_n(row$institutions_affiliated),
    unit    = "unique e-mail domains",
    status  = st$status, tone = st$tone, pending = FALSE)
}

me_metric_regions <- function(region_values, min_share = cfg$me_region_min_share) {
  tg <- me_region_target(region_values)
  if (!is.null(tg)) min_share <- tg$value
  chk <- me_region_check(region_values, min_share)
  if (is.null(chk)) return(me_metric(me_specs$regions, status = "Awaiting country file"))
  n_ok <- chk$n_regions - length(chk$below)
  me_metric(
    me_specs$regions,
    value   = sprintf("%d of %d", n_ok, chk$n_regions),
    unit    = sprintf("WHO regions at %s or more", fmt_pct(min_share, 0)),
    status  = if (is.null(tg)) "No target set" else if (length(chk$below) == 0) "Target met" else
      sprintf("%d under %s", length(chk$below), fmt_pct(min_share, 0)),
    tone    = if (is.null(tg)) "neutral" else if (length(chk$below) == 0) "good" else "bad",
    pending = FALSE)
}

# Share of members in two or more communities against the target of the quarter's year (10% in 2026)
me_metric_multi_community <- function(values) {
  row <- values %>% filter(!is.na(multi_share)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(me_metric(me_specs$multi_community, status = "No data yet"))
  st <- me_target_status(row$multi_share, me_target_for(me_specs$multi_community, row$quarter))
  me_metric(
    me_specs$multi_community,
    value   = fmt_pct(row$multi_share),
    unit    = "of members in two or more communities",
    status  = st$status, tone = st$tone, pending = FALSE)
}

me_pct_per_quarter <- function(x) paste0(formatC(x, format = "f", digits = 0), "% per quarter")

# Each builder returns list(main, target, compare): cells of list(label, value, note). me_headline()
# draws them in one row, all with the same structure (small label, value, note): the KPI first and
# larger, then the year's target (a coloured dot and "Target met" or "Below target" as its note),
# then the comparisons. Comparisons without data are left out rather than shown as dashes.

# Target cell: "2026 target", the target, and whether it is met (`tone` colours the dot)
me_target_cell <- function(tg, met, fmt, below = "Below target") {
  if (is.null(tg)) return(list(label = "Target", value = "Not set", note = NULL, tone = "neutral"))
  list(label = sprintf("%s target", tg$year), value = fmt(tg$value),
       note = if (is.na(met)) NULL else if (met) "Target met" else below,
       tone = if (is.na(met)) "neutral" else if (met) "good" else "bad")
}

# The change on the previous quarter and a year earlier (me_change_stats) as cells; quarters
# without data are dropped
me_compare <- function(values, column, fmt = me_signed, show = fmt_n) {
  cs <- me_change_stats(values, column, fmt, show)
  labels <- c("On previous quarter" = "vs previous quarter", "On a year earlier" = "vs a year earlier")
  cs <- Filter(function(x) !identical(x$value, "\u2014"), cs)
  lapply(cs, function(x) { x$label <- labels[[x$label]]; x })
}

me_growth_headline <- function(growth) {
  row <- growth %>% filter(!is.na(members)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(NULL)
  rate <- row$cqgr_n * 100
  tg <- me_target_for(me_specs$growth, row$quarter)
  rates <- growth %>% filter(!is.na(members)) %>% mutate(rate = cqgr_n * 100)
  list(
    main = list(label = "Average growth per quarter",
                value = if (is.na(rate)) "\u2014" else fmt_change(rate, 1),
                note = if (is.na(rate)) sprintf("needs %d quarter-ends of data", cfg$me_cqgr_quarters + 1) else
                  sprintf("last %d quarters: %s \u2192 %s members", cfg$me_cqgr_quarters,
                          fmt_n(row$begin_members), fmt_n(row$members))),
    target = me_target_cell(tg, if (is.null(tg) || is.na(rate)) NA else rate >= tg$value, me_pct_per_quarter),
    compare = if (is.na(rate)) list() else
      me_compare(rates, "rate", fmt = me_points, show = function(x) fmt_change(x, 1)))
}

me_institution_headline <- function(values, top) {
  values <- me_add_affiliated(values)
  row <- values %>% filter(!is.na(institutions_affiliated)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(NULL)
  tg <- me_target_for(me_specs$institutions, row$quarter)
  list(
    main = list(label = "Institutions", value = fmt_n(row$institutions_affiliated),
                note = "unique e-mail domains; personal e-mail not counted"),
    target = me_target_cell(tg, if (is.null(tg)) NA else row$institutions_affiliated >= tg$value, fmt_n),
    compare = me_compare(values, "institutions_affiliated"))
}

# Regions: `tg` is the year's target (NULL before 2026); `chk` is me_region_check() at its threshold
me_region_headline <- function(chk, tg = NULL, min_share = cfg$me_region_min_share) {
  if (is.null(chk)) return(NULL)
  n_below <- length(chk$below)
  list(
    main = list(label = sprintf("Regions at %s or more", fmt_pct(min_share, 0)),
                value = sprintf("%d of %d", chk$n_regions - n_below, chk$n_regions),
                note = "WHO regions; share of members with a known country"),
    target = me_target_cell(tg, if (is.null(tg)) NA else n_below == 0,
                            function(x) sprintf("No region under %s", fmt_pct(x, 0)),
                            below = sprintf("%d %s under", n_below, if (n_below == 1) "region" else "regions")),
    compare = if (n_below > 0) list(list(label = sprintf("Under %s", fmt_pct(min_share, 0)),
                                         value = paste(chk$below, collapse = ", "))) else list())
}

# A KPI not measured yet, in the same shape. With `quarter` and `fmt`, the target of that quarter's
# year is shown (without met / below, since there is no value).
me_pending_headline <- function(spec, note = "definition, method and sources to agree", quarter = NULL, fmt = NULL) {
  tg <- if (is.null(fmt)) NULL else me_target_for(spec, quarter)
  list(main = list(label = "Status", value = "Not measured yet", text = TRUE, note = note),
       target = if (is.null(tg)) list(label = "Target", value = "Not set", note = NULL, tone = "neutral") else
         list(label = sprintf("%s target", tg$year), value = fmt(tg$value), note = NULL, tone = "neutral"),
       compare = list())
}

# Draws a headline from the builders above: one row of cells, the KPI first
me_headline <- function(h) {
  if (is.null(h)) return(NULL)
  cell <- function(x, class) {
    htmltools::tags$div(
      class = paste("me-cell", class, if (isTRUE(x$text)) "me-cell-text"),
      htmltools::tags$div(class = "me-cell-label", x$label),
      htmltools::tags$div(class = "me-cell-value", x$value),
      if (!is.null(x$note)) htmltools::tags$div(
        class = paste("me-cell-note", if (isTRUE(x$tone %in% c("good", "bad"))) "me-cell-status"),
        if (isTRUE(x$tone %in% c("good", "bad"))) htmltools::tags$span(class = paste("me-dot", x$tone)),
        x$note))
  }
  htmltools::tags$div(
    class = "me-strip",
    cell(h$main, "me-cell-main"),
    if (!is.null(h$target)) cell(h$target, "me-cell-target"),
    lapply(h$compare, cell, class = "me-cell-compare"))
}

# Row layout of the members-in-2+-communities panel: the share, the year's target, and the change in
# points on the previous quarter and a year earlier
me_multi_headline <- function(values) {
  row <- values %>% filter(!is.na(multi_share)) %>% slice_tail(n = 1)
  if (nrow(row) == 0) return(NULL)
  tg <- me_target_for(me_specs$multi_community, row$quarter)
  list(
    main = list(label = "Members in 2+ communities", value = fmt_pct(row$multi_share),
                note = sprintf("%s of %s members", fmt_n(row$multi), fmt_n(row$members))),
    target = me_target_cell(tg, if (is.null(tg)) NA else row$multi_share >= tg$value,
                            function(x) sprintf("%s%% or more", x)),
    compare = me_compare(values, "multi_share", fmt = me_points, show = fmt_pct))
}

# Anchor of a KPI's panel on the page, from its name in the metrics list: growth -> #me-growth
me_anchor <- function(key) paste0("me-", gsub("_", "-", key))

# Summary tiles, grouped by section. Coloured like the Overview's KPI cards: brand blue with white
# text, the value in the "target met" green when the target is met; grey while there is no data.
# A tile links to its KPI panel. `metrics` is a named list (names give the panel anchors).
me_tiles <- function(metrics) {
  keys <- names(metrics)
  sections <- unique(vapply(metrics, `[[`, "", "section"))
  htmltools::tagList(lapply(sections, function(sec) {
    in_sec <- keys[vapply(metrics, function(m) m$section == sec, logical(1))]
    htmltools::tags$div(
      class = "me-tile-group",
      htmltools::tags$div(class = "me-tile-section", sec),
      htmltools::tags$div(
        class = "me-tiles",
        lapply(in_sec, function(k) {
          m <- metrics[[k]]
          htmltools::tags$a(
            href = paste0("#", me_anchor(k)),
            class = paste("me-tile", if (m$pending) "pending"),
            htmltools::tags$div(class = "me-tile-name", m$short),
            htmltools::tags$div(class = paste("me-tile-value", if (identical(m$tone, "good")) "met"), m$value),
            htmltools::tags$div(class = "me-tile-unit", if (is.null(m$unit)) m$baseline else m$unit),
            htmltools::tags$div(class = "me-tile-status", m$status)
          )
        })
      )
    )
  }))
}

# Anchor of a KPI's item in the calculation details: growth -> calc-growth
me_calc_anchor <- function(key) paste0("calc-", gsub("_", "-", key))

# Line under a KPI's name: "Discourse · Quarterly", and a link to how it is calculated
# (`key` names the KPI; the link opens its item in the calculation details)
me_source_label <- function(spec, key = NULL) {
  htmltools::tags$div(
    class = "me-meta",
    htmltools::tags$span(class = "me-meta-text",
                         paste0(me_spec_source(spec),
                                if (!is.null(spec$frequency)) paste0(" \u00b7 ", spec$frequency))),
    if (!is.null(key)) htmltools::tags$a(class = "me-calc-link me-no-print", href = paste0("#", me_calc_anchor(key)),
                                         "How it's calculated")
  )
}

# The framework's definition of a metric, for the calculation details: the fields useful for
# reference (no rationale, owners, working notes or placeholders such as "To be defined" or "to find").
me_spec_details <- function(spec) {
  facts <- c(Definition = spec$definition,
             `Data source` = if (!is.null(spec$source)) spec$source else spec$mechanism,
             Frequency = spec$frequency, Baseline = spec$baseline, Targets = spec$target,
             Limitations = spec$limitations)
  facts <- facts[!grepl("^to (be|find|get|decide)|to (find|get|decide)\\b|\\?", facts, ignore.case = TRUE)]
  htmltools::tags$dl(
    class = "me-definition",
    lapply(names(facts), function(k) htmltools::tagList(htmltools::tags$dt(k), htmltools::tags$dd(facts[[k]])))
  )
}

# Small label above a chart inside a KPI panel, in the style of the key-figure labels
me_chart_label <- function(text) htmltools::tags$div(class = "me-chart-label", text)

# Page header: the quarter, with the two downloads side by side in one style.
# "Download PDF" opens the print dialog ("Save as PDF"; print layout in assets/me.css); the file
# is named after `file_title`. `excel` is the link from me_excel_download().
me_header <- function(quarter, file_title, excel = NULL) {
  # (links to an item of the calculation details open it: see the tabs script in pages/me.qmd)
  js <- sprintf('(function () { var t = %s, old = document.title;
  window.addEventListener("beforeprint", function () { document.title = t; });
  window.addEventListener("afterprint", function () { document.title = old; }); })();',
                jsonlite::toJSON(file_title, auto_unbox = TRUE))
  htmltools::tags$div(
    class = "me-header",
    htmltools::tags$div(class = "me-asof",
                        htmltools::tags$strong(quarter)),
    htmltools::tags$div(
      class = "me-actions me-no-print",
      excel,
      htmltools::tags$button(type = "button", class = "me-action", onclick = "window.print()",
                             title = "Opens the print dialog: choose Save as PDF", "Download PDF")
    ),
    htmltools::tags$script(htmltools::HTML(js))
  )
}

# Files and links shared in the latest quarter against the target of its year (100 per quarter in
# 2026; no target from 2028, when the indicator is updated with the Commons)
me_metric_resources <- function(res) {
  if (is.null(res)) {
    m <- me_metric(me_specs$resources_shared, unit = "files and links shared in the quarter", status = "Awaiting data")
    m$note <- "A Discourse query is ready: run queries/forum-daily.sql in the forum's Data Explorer and download the result into data/raw/, then run scripts/ingest-data.R."
    return(m)
  }
  row <- slice_tail(res, n = 1)
  shared <- row$files_shared + row$resource_links
  st <- me_target_status(shared, me_target_for(me_specs$resources_shared, row$quarter))
  me_metric(me_specs$resources_shared, value = fmt_n(shared),
            unit = "files and links shared in the quarter",
            status = st$status, tone = st$tone, pending = FALSE)
}

# Row layout of the resources panel: files and links together (Discourse only so far), the year's
# target, and the change on the previous quarter and a year earlier
me_resources_headline <- function(res) {
  if (is.null(res)) return(NULL)
  res <- mutate(res, shared = files_shared + resource_links)
  row <- slice_tail(res, n = 1)
  tg <- me_target_for(me_specs$resources_shared, row$quarter)
  list(
    main = list(label = "Files and links shared", value = fmt_n(row$shared),
                note = sprintf("%s, Discourse only so far: %s %s, %s %s to code and data", row$quarter,
                               fmt_n(row$files_shared), if (row$files_shared == 1) "file" else "files",
                               fmt_n(row$resource_links), if (row$resource_links == 1) "link" else "links")),
    target = me_target_cell(tg, if (is.null(tg)) NA else row$shared >= tg$value,
                            function(x) sprintf("%s per quarter", fmt_n(x))),
    compare = me_compare(res, "shared"))
}

me_fmt_nps <- function(x) ifelse(is.na(x), "\u2014", sprintf("%+.0f", x))

# Tile and status of a survey metric. Metrics with yearly targets (NPS and found collaborators, from
# the framework of 3 Dec 2026) are checked against the target of the edition's year; the others have
# no target yet. `unit` is the tile's one-liner.
me_metric_survey <- function(spec, s, key, unit) {
  if (is.null(s)) return(me_metric(spec, unit = "First survey Q4 2026"))
  row <- slice_tail(s, n = 1)
  value <- row[[key]]
  shown <- if (key == "nps") me_fmt_nps(value) else fmt_pct(value, 0)
  if (!is.null(spec$targets)) {
    st <- me_target_status(value, me_target_for(spec, paste("Q4", me_edition_year(row$edition))))
    return(me_metric(spec, value = shown, unit = unit, status = st$status, tone = st$tone, pending = FALSE))
  }
  me_metric(spec, value = shown, unit = sprintf("%s, %s", unit, row$edition),
            status = "No target set", tone = "neutral", pending = FALSE)
}

# Row layout of a survey panel (as the Overarching panels): the latest edition's figure, the target of
# its year, and the change since the previous edition in points (once there are two)
me_survey_headline <- function(s, key, spec) {
  if (is.null(s)) return(NULL)
  r <- slice_tail(s, n = 1)
  value <- r[[key]]
  show <- if (key == "nps") me_fmt_nps else function(x) fmt_pct(x, 0)
  base <- switch(key,
    nps = sprintf("%s survey: %s responses, %s from non-members", r$edition, fmt_n(r$responses), fmt_n(r$non_members)),
    sprintf("%s of %s respondents, %s survey (%s %s)", fmt_n(r[[paste0(key, "_yes")]]),
            fmt_n(r$responses), r$edition, fmt_n(r$non_members),
            if (r$non_members == 1) "non-member" else "non-members"))
  label <- c(nps = "Net Promoter Score", connection = "Made a new connection", collaborate = "Found collaborators",
             insight = "Less effort or time to insight", policy = "Reported policy or response impact")[[key]]
  tg <- me_target_for(spec, paste("Q4", me_edition_year(r$edition)))
  fmt_target <- if (key == "nps") function(x) sprintf("%s or more", x) else function(x) sprintf("%s%% or more", x)
  prev <- if (nrow(s) > 1) s[nrow(s) - 1, ] else NULL
  list(
    main = list(label = label, value = show(value), note = base),
    target = me_target_cell(tg, if (is.null(tg) || is.na(value)) NA else value >= tg$value, fmt_target),
    compare = if (is.null(prev)) list() else
      list(list(label = "vs previous survey", value = me_points(value - prev[[key]], 0),
                note = sprintf("%s: %s", prev$edition, show(prev[[key]])))))
}

# Footnote: which "improved your analytical work" answers count
me_insight_footnote <- function(insight = cfg$me_insight_answers) {
  paste0("* Counted as less effort or time to insight: ", paste(insight, collapse = ", "), ".")
}

# Key figures of one platform ("GitHub" or "WordPress") for the Engagement and reach panel: the latest
# quarter in `platforms` (me_platform_quarters()) with the previous quarter underneath. `measures`
# names the figures shown (measure = label); figures without a value are left out. NULL without data.
me_platform_strip <- function(platforms, src, measures, title) {
  d <- if (is.null(platforms)) NULL else platforms[platforms$source == src, ]
  if (is.null(d) || nrow(d) == 0) return(NULL)
  key <- function(q) as.integer(substr(q, 4, 7)) * 10 + as.integer(substr(q, 2, 2))
  qs <- unique(d$quarter)
  qs <- qs[order(key(qs))]
  last <- qs[length(qs)]
  prev <- if (length(qs) > 1) qs[length(qs) - 1] else NA
  val <- function(m, q) { x <- d$value[d$measure == m & d$quarter == q]; if (length(x) == 0) NA_real_ else x[1] }
  show <- function(m, x) if (m == "Pageviews per visitor") formatC(x, format = "f", digits = 1) else fmt_n(x)
  cells <- lapply(names(measures), function(m) {
    v <- val(m, last)
    if (is.na(v)) return(NULL)
    p <- if (is.na(prev)) NA_real_ else val(m, prev)
    list(label = measures[[m]], value = show(m, v), note = if (!is.na(p)) sprintf("%s: %s", prev, show(m, p)))
  })
  cells <- Filter(Negate(is.null), cells)
  if (length(cells) == 0) return(NULL)
  htmltools::tagList(
    me_chart_label(sprintf("%s, %s", title, last)),
    htmltools::tags$div(class = "me-strip", lapply(cells, function(x) {
      htmltools::tags$div(class = "me-cell me-cell-compare",
                          htmltools::tags$div(class = "me-cell-label", x$label),
                          htmltools::tags$div(class = "me-cell-value", x$value),
                          if (!is.null(x$note)) htmltools::tags$div(class = "me-cell-note", x$note))
    })))
}
