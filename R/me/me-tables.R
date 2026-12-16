# M&E tables: quarterly values, calculation details and the Excel download. Each returns a data
# frame of strings for kable_collab(); "—" marks a value not measured.

# The quarterly values as shown on the page: each indicator,
# formatted like the rest of the page. Each row's source is a small line under its name, so every
# quarter fits on the page; the Excel export keeps it as a column.
me_table_tracking <- function(tr) {
  q <- tr$quarters
  fmt <- function(x, format) {
    switch(format,
           n = me_dash(x, fmt_n),
           signed = me_dash(x, me_signed),
           change = me_dash(x, function(v) fmt_change(v, 1)),
           pct = me_dash(x, fmt_pct),
           dec1 = me_dash(x, function(v) formatC(v, format = "f", digits = 1)),
           regions = me_dash(x, function(v) sprintf("%d of %d", as.integer(v), tr$n_regions)))
  }
  with_source <- function(name, source) {
    paste0(htmltools::htmlEscape(name), '<span class="me-source">', htmltools::htmlEscape(source), "</span>")
  }
  vals <- do.call(rbind, lapply(seq_len(nrow(tr$rows)), function(i) fmt(tr$rows$values[[i]], tr$rows$format[i])))
  colnames(vals) <- q$quarter
  bind_cols(tibble(Indicator = with_source(tr$rows$indicator, tr$rows$data_source)),
            as_tibble(vals, .name_repair = "minimal"))
}

# "Download Excel" link with the quarterly values embedded in the page. One sheet, Quarterly values:
# every KPI (with data or not): section, KPI, indicator, data source (short: "Discourse", "Survey"; the
# older mechanism for sections not yet redone), unit, one column per quarter (numbers) and
# notes; blank cells are quarters to collect. After a blank row, the draft
# warning, in case the file is passed on without the page.
# `metrics` is the page's named list of metrics (me_metric objects).
me_excel_download <- function(tr, metrics, file_name) {
  q <- tr$quarters
  measured <- tr$rows %>%
    transmute(kpi, Indicator = indicator, `Data source` = data_source, Unit = unit, values,
              Notes = note)
  pending_keys <- setdiff(names(metrics), measured$kpi)
  pending <- tibble(
    kpi = pending_keys,
    Indicator = vapply(metrics[pending_keys], `[[`, "", "name"),
    `Data source` = vapply(metrics[pending_keys], me_spec_source, ""),
    Unit = "",
    values = rep(list(rep(NA_real_, nrow(q))), length(pending_keys)),
    Notes = vapply(metrics[pending_keys], function(m) {
      paste0(m$status, if (!is.null(m$unit)) paste0(": ", m$unit), ".")
    }, "")
  )
  all_rows <- bind_rows(measured, pending) %>%
    mutate(order = match(kpi, names(metrics))) %>%
    arrange(order)
  values <- tibble(Section = vapply(metrics[all_rows$kpi], `[[`, "", "section"),
                   KPI = vapply(metrics[all_rows$kpi], `[[`, "", "name"),
                   Indicator = all_rows$Indicator, `Data source` = all_rows$`Data source`, Unit = all_rows$Unit)
  for (i in seq_len(nrow(q))) {
    values[[q$quarter[i]]] <- vapply(all_rows$values, function(v) round(v[i], 2), numeric(1))
  }
  values$Notes <- all_rows$Notes
  values <- bind_rows(values, tibble(Section = c(NA, "Draft: KPIs and numbers are subject to change.")))
  path <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(`Quarterly values` = values), path)
  href <- paste0("data:application/vnd.openxmlformats-officedocument.spreadsheetml.sheet;base64,",
                 base64enc::base64encode(path))
  unlink(path)
  htmltools::tags$a(class = "me-action", href = href, download = file_name, "Download Excel")
}

# The inputs of each trailing CQGR, so it can be recalculated by hand
me_table_cqgr <- function(growth, n = cfg$me_cqgr_quarters) {
  growth %>%
    filter(!is.na(cqgr_n)) %>%
    transmute(
      Quarter          = quarter,
      From             = begin_quarter,
      `Start members`  = fmt_n(begin_members),
      `End members`    = fmt_n(members),
      `End ÷ start` = formatC(members / begin_members, format = "f", digits = 4),
      !!sprintf("CQGR (%d quarters)", n) := fmt_change(cqgr_n * 100, 2)
    )
}

# A metric's yearly targets as one row, one column per year (formatted by `fmt`)
me_table_targets <- function(spec, fmt) {
  if (is.null(spec$targets)) return(tibble(Target = "Not set"))
  bind_cols(tibble(` ` = "Target"),
            as_tibble(as.list(stats::setNames(vapply(spec$targets, fmt, ""), names(spec$targets)))))
}

me_table_projection <- function(projection) {
  projection %>%
    transmute(
      Quarter             = quarter,
      `Quarters ahead`    = as.character(k),
      `Rate used`         = fmt_change(rate * 100, 2),
      `Projected members` = fmt_n(projected)
    )
}

# Members and share per region for the latest quarters with data: "1,234 (45.6%)"
me_table_regions <- function(region_values, quarters_shown = 4) {
  keep <- utils::tail(unique(region_values$quarter), quarters_shown)
  latest <- last(keep)
  region_values %>%
    filter(quarter %in% keep) %>%
    mutate(cell = sprintf("%s (%s)", fmt_n(members), fmt_pct(share))) %>%
    select(region, quarter, cell) %>%
    tidyr::pivot_wider(names_from = quarter, values_from = cell) %>%
    left_join(region_values %>% filter(quarter == latest) %>% select(region, share), by = "region") %>%
    arrange(desc(share)) %>%
    select(Region = region, all_of(keep))
}

# Institutions in the top n of any of the latest quarters, with members per quarter and the rank
# when it is in that quarter's top n: "812 (#1)"; "—" when the institution has no member then.
me_table_top_institutions <- function(values, n = cfg$me_top_institutions, quarters_shown = 4,
                                      reference = NULL) {
  per_q <- me_institution_ranks(values, quarters_shown, reference)
  quarters <- unique(per_q$quarter)
  keep <- per_q %>% filter(rank <= n) %>% pull(institution) %>% unique()
  latest <- per_q %>% filter(quarter == last(quarters)) %>% select(institution, latest = members)
  per_q %>%
    filter(institution %in% keep) %>%
    mutate(cell = ifelse(rank <= n, sprintf("%s (#%d)", fmt_n(members), rank), fmt_n(members))) %>%
    select(institution, quarter, cell) %>%
    tidyr::pivot_wider(names_from = quarter, values_from = cell, values_fill = "\u2014") %>%
    left_join(latest, by = "institution") %>%
    arrange(desc(coalesce(latest, 0L)), institution) %>%
    select(Institution = institution, all_of(quarters))
}

# The query result as a table for the calculation details: one row per measure, one column per quarter
me_table_forum <- function(df, labels) {
  cols <- names(labels)
  out <- as_tibble(stats::setNames(lapply(seq_len(nrow(df)), function(i) {
    vapply(cols, function(cl) fmt_n(df[[cl]][i]), "")
  }), df$quarter))
  bind_cols(tibble(Measure = unname(labels)), out)
}

# The editions as a table for the calculation details: one row per measure, one column per edition
me_table_survey <- function(s) {
  rows <- list(
    "Responses" = fmt_n(s$responses),
    "Of which not Collaboratory members" = fmt_n(s$non_members),
    "Net Promoter Score" = me_fmt_nps(s$nps),
    "Promoters (9\u201310) / detractors (0\u20136)" = sprintf("%s / %s", fmt_pct(s$promoters, 0), fmt_pct(s$detractors, 0)),
    "Made a new connection" = sprintf("%s (%s of %s)", fmt_pct(s$connection, 0), fmt_n(s$connection_yes), fmt_n(s$connection_n)),
    "Found collaborators" = sprintf("%s (%s of %s respondents; %s no, %s not looking)", fmt_pct(s$collaborate, 0),
                                    fmt_n(s$collaborate_yes), fmt_n(s$responses), fmt_n(s$collaborate_no),
                                    fmt_n(s$not_looking)),
    "Less effort or time to insight" = sprintf("%s (%s of %s respondents)", fmt_pct(s$insight, 0), fmt_n(s$insight_yes),
                                               fmt_n(s$responses)),
    "Policy or response impact" = sprintf("%s (%s of %s respondents; %s not sure)", fmt_pct(s$policy, 0), fmt_n(s$policy_yes),
                                          fmt_n(s$responses), fmt_n(s$policy_unsure))
  )
  out <- as_tibble(stats::setNames(lapply(seq_len(nrow(s)), function(i) vapply(rows, function(x) x[i], "")), s$edition))
  bind_cols(tibble(Measure = names(rows)), out)
}

# Top WordPress pages of the latest quarter in `pages` (read_wordpress_pages()), for the Engagement and
# reach panel: a list of the quarter and the table, or NULL when no pages were entered.
me_table_wordpress_pages <- function(pages) {
  if (is.null(pages)) return(NULL)
  key <- function(q) as.integer(substr(q, 4, 7)) * 10 + as.integer(substr(q, 2, 2))
  latest <- pages$quarter[which.max(key(pages$quarter))]
  p <- pages[pages$quarter == latest, ]
  list(quarter = latest,
       table = tibble(Page = paste0(htmltools::htmlEscape(p$page),
                                   ifelse(is.na(p$page_type), "", paste0('<span class="me-source">',
                                                                         htmltools::htmlEscape(p$page_type), "</span>"))),
                      Visitors = fmt_n(p$visitors), Pageviews = fmt_n(p$pageviews)))
}

# Events led by each community of practice per closed quarter (me_cop_events()), most active first;
# a dash for a quarter without events.
me_table_cop_activities <- function(cop) {
  if (is.null(cop)) return(NULL)
  key <- function(q) as.integer(substr(q, 4, 7)) * 10 + as.integer(substr(q, 2, 2))
  qs <- unique(cop$quarter)
  qs <- qs[order(key(qs))]
  counts <- cop %>% count(organised_by, quarter)
  totals <- counts %>% group_by(organised_by) %>% summarise(total = sum(n), .groups = "drop") %>%
    arrange(desc(total), organised_by)
  cells <- lapply(qs, function(q) {
    vapply(totals$organised_by, function(o) {
      x <- counts$n[counts$organised_by == o & counts$quarter == q]
      if (length(x) == 0) "—" else fmt_n(x)
    }, character(1), USE.NAMES = FALSE)
  })
  names(cells) <- qs
  bind_cols(tibble(Community = htmltools::htmlEscape(totals$organised_by)), as_tibble(cells),
            tibble(Total = fmt_n(totals$total)))
}
