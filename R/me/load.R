# M&E page code (pages/me.qmd), in six files by role. Requires config.R, metrics.R, read-data.R
# and quarters.R. The M&E page is a draft and is not published (see drafts in _quarto.yml).
for (f in c("me-specs.R", "me-calc.R", "me-survey.R", "me-panels.R", "me-tables.R", "me-charts.R")) {
  source(here::here("R", "me", f))
}
