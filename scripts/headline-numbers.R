# Headline numbers: every KPI the pages show, calculated with the pages' own code, saved under a
# label so two runs can be compared (for example before and after a change to a calculation).
#
#   Rscript scripts/headline-numbers.R before
#   Rscript scripts/headline-numbers.R after --compare before
#
# Writes data/checks/headlines-<label>.tsv (counts and shares only, no member data). With
# --compare, prints every measure whose value differs from the other run. --all prints every row.
# A section whose input file is missing is skipped with a note; the others still run.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0 || startsWith(args[1], "--")) {
  stop("Usage: Rscript scripts/headline-numbers.R <label> [--compare <label>] [--all]", call. = FALSE)
}
label      <- args[1]
compare_to <- if ("--compare" %in% args) args[which(args == "--compare") + 1] else NA_character_
show_all   <- "--all" %in% args
if (!grepl("^[A-Za-z0-9_-]+$", label)) stop("Labels use letters, digits, - and _ only.", call. = FALSE)

suppressMessages(suppressWarnings(source(here::here("R", "shared", "setup.R"), echo = FALSE)))
source(here::here("R", "shared", "config.R"))
source(here::here("R", "shared", "metrics.R"))

dir_checks <- here::here("data", "checks")
check_file <- function(lbl) file.path(dir_checks, paste0("headlines-", lbl, ".tsv"))

# ---- Collecting --------------------------------------------------------------------------------

rows <- list()
add <- function(section, measure, value) {
  value <- if (inherits(value, "Date")) format(value)
           else if (is.numeric(value)) ifelse(is.na(value), NA_character_, format(round(value, 4), scientific = FALSE, trim = TRUE))
           else as.character(value)
  rows[[length(rows) + 1]] <<- tibble(section = section, measure = measure, value = value)
}
add_shares <- function(section, prefix, names, values) {
  for (i in seq_along(names)) add(section, paste0(prefix, names[i]), values[i])
}

# Runs one section; a missing input skips it with a note instead of stopping the script
section <- function(name, code) {
  ok <- tryCatch({ force(code); TRUE }, error = function(e) {
    why <- gsub("\\s+", " ", gsub(paste0(here::here(), "/"), "", conditionMessage(e), fixed = TRUE))
    message("Skipped ", name, ": ", trimws(why))
    add(name, "skipped", trimws(why))
    FALSE
  })
  invisible(ok)
}

section("overview", {
  suppressWarnings(source(here::here("R", "shared", "members.R"), echo = FALSE))
  source(here::here("R", "report", "weekly-kpis.R"), echo = FALSE)
  add("overview", "history_date", history_date)
  add("overview", "members", total_users)
  add("overview", "new_members", users_joined_last_month)
  add("overview", "active_pct", latest_kpi$active)
  add("overview", "posting_pct", latest_kpi$posting)
  add("overview", "retention_pct", latest_kpi$retention)
  add("overview", "engagement_moderate_high_pct", latest_kpi$engagement_mod_high)
  add("overview", "institutions", institutions$institutions)
  add("overview", "email_domains_all", institutions$unique_domains)
  add("overview", "institutions_shown", institutions_label)
  add("overview", "who_share_pct", institutions$who_share * 100)
})

section("communities", {
  source(here::here("R", "report", "communities.R"), echo = FALSE)
  add("communities", "networks", count_network)
  add("communities", "cops", count_cop)
  add("communities", "groups", count_group)
  add("communities", "cross_community_pct", cross_community_share)
  for (df in list(df_network, df_cop, df_group)) add_shares("communities", "members_", df$Tags, df$Members)
})

section("representation", {
  source(here::here("R", "report", "regions.R"), echo = FALSE)
  geo <- geo_latest(); region_summary <- geo$region_summary
  add("representation", "countries", geo$n_countries)
  add("representation", "regions", geo$n_regions)
  located <- sum(region_summary$n_members, na.rm = TRUE)
  add("representation", "members_located", located)
  add_shares("representation", "members_", region_summary$who_region, region_summary$n_members)
  add_shares("representation", "share_pct_", region_summary$who_region, region_summary$n_members / located * 100)
  add_shares("representation", "countries_", region_summary$who_region, region_summary$n_countries)
})

section("engagement", {
  latest <- kpi_weekly %>% slice_max(week, n = 1)
  add("engagement", "active_members", latest$active_count)
  lv <- engagement_weekly %>% filter(week == max(week))
  add_shares("engagement", "engagement_pct_", lv$level, lv$share * 100)
  now <- history_wide(kpi_history) %>% filter(date == history_date)
  act <- history_levels(now, "seen_", activity_levels)
  add_shares("engagement", "activity_", act$level, act$n)
  for (m in grep("^avg_", names(now), value = TRUE)) add("engagement", m, now[[m]])
  source(here::here("R", "report", "monthly-activity.R"), echo = FALSE)
  add("engagement", "forum_stats_date", forum_stats_date)
  add("engagement", "signups_total", sum(signups_monthly_filtered$Total_Signups, na.rm = TRUE))
  for (col in c("Total_Posts", "Total_Likes", "Total_Topics")) {
    add("engagement", paste0(tolower(sub("Total_", "", col)), "_total"), sum(combined_monthly[[col]], na.rm = TRUE))
  }
})

section("survey", {
  source(here::here("R", "report", "survey.R"), echo = FALSE)
  for (s in survey_results) {
    p <- paste0(s$id, "_")
    add("survey", paste0(p, "responses"), s$n)
    add("survey", paste0(p, "nps"), s$nps_score)
    add("survey", paste0(p, "promoters_pct"), s$promoters)
    add("survey", paste0(p, "passives_pct"), s$passives)
    add("survey", paste0(p, "detractors_pct"), s$detractors)
    add("survey", paste0(p, "satisfied_pct"), s$sat_positive)
    add("survey", paste0(p, "top_offering_pct"), s$top_offering_pct)
  }
})

section("me", {
  source(here::here("R", "shared", "quarters.R"), echo = FALSE)
  source(here::here("R", "report", "regions.R"), echo = FALSE)
  source(here::here("R", "me", "load.R"), echo = FALSE)
  connection_of <- function(df) {
    cc <- cross_community(df, parent_lookup, top_cop_tags)
    tibble(multi = as.integer(cc$multi), multi_share = cc$share)
  }
  quarters <- history_quarters(kpi_history)
  values <- me_quarter_values(quarters, kpi_history,
                              extra = if (exists("parent_lookup")) connection_of else NULL)
  values <- me_add_affiliated(me_growth(values)) %>% filter(!is.na(members))
  for (i in seq_len(nrow(values))) {
    q <- paste0(gsub(" ", "_", values$quarter[i]), "_")
    add("me", paste0(q, "members"), values$members[i])
    add("me", paste0(q, "growth_pct"), values$growth_q[i] * 100)
    add("me", paste0(q, "cqgr_pct"), values$cqgr_n[i] * 100)
    add("me", paste0(q, "institutions_all"), values$institutions[i])
    add("me", paste0(q, "institutions_affiliated"), values$institutions_affiliated[i])
    if ("multi_share" %in% names(values)) add("me", paste0(q, "multi_community_pct"), values$multi_share[i])
  }
  regions <- me_region_values(me_geo_files(quarters), read_country_codes())
  if (!is.null(regions)) {
    for (i in seq_len(nrow(regions))) {
      add("me", paste0(gsub(" ", "_", regions$quarter[i]), "_region_pct_", regions$region[i]), regions$share[i])
    }
  }
  res <- me_forum_quarters(if (exists("forum_daily")) forum_daily else NULL)
  if (!is.null(res)) {
    for (i in seq_len(nrow(res))) {
      q <- paste0(gsub(" ", "_", res$quarter[i]), "_")
      add("me", paste0(q, "files_shared"), res$files_shared[i])
      add("me", paste0(q, "resource_links"), res$resource_links[i])
    }
  }
  srv <- me_survey_summary(read_me_surveys())
  if (!is.null(srv)) {
    for (i in seq_len(nrow(srv))) {
      p <- paste0("survey_", gsub(" ", "_", srv$edition[i]), "_")
      for (col in c("responses", "non_members", "nps", "collaborate", "connection", "insight", "policy")) {
        add("me", paste0(p, col), srv[[col]][i])
      }
    }
  }
})

out <- bind_rows(rows)

# ---- Saving and comparing ----------------------------------------------------------------------

dir.create(dir_checks, showWarnings = FALSE, recursive = TRUE)
stop_if_identifiers(out, "headline numbers")
write_tsv(out, check_file(label), na = "")
cat(sprintf("Saved %d measures to %s\n", nrow(out), sub(paste0(here::here(), "/"), "", check_file(label))))

if (!is.na(compare_to)) {
  if (!file.exists(check_file(compare_to))) stop("No saved run labelled '", compare_to, "'.", call. = FALSE)
  old <- read_tsv(check_file(compare_to), col_types = cols(.default = "c"), na = "")
  cmp <- full_join(old, out, by = c("section", "measure"), suffix = c("_old", "_new")) %>%
    mutate(
      n_old  = suppressWarnings(as.numeric(value_old)),
      n_new  = suppressWarnings(as.numeric(value_new)),
      change = ifelse(!is.na(n_old) & !is.na(n_new), format(round(n_new - n_old, 4), trim = TRUE), ""),
      same   = (is.na(value_old) & is.na(value_new)) | (!is.na(value_old) & !is.na(value_new) & value_old == value_new)
    )
  shown <- if (show_all) cmp else filter(cmp, !same)
  cat(sprintf("\nCompared with '%s': %d of %d measures differ.\n\n", compare_to, sum(!cmp$same), nrow(cmp)))
  if (nrow(shown) > 0) {
    tbl <- shown %>% transmute(section, measure, old = coalesce(value_old, "(none)"),
                               new = coalesce(value_new, "(none)"), change)
    names(tbl)[3:4] <- c(compare_to, label)
    tbl <- rbind(names(tbl), as.matrix(tbl))
    widths <- apply(nchar(tbl), 2, max)
    for (r in seq_len(nrow(tbl))) cat(paste(mapply(formatC, tbl[r, ], width = -widths), collapse = "  "), "\n")
  }
}
