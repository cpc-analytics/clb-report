# KPI series from the kpi-history query (queries/kpi-history.sql). Requires load-data.R.
# Defines:
#   kpi_weekly             active members per week
#   monthly_posters_kpi    posting activity per week
#   engagement_weekly      engagement levels per week (counts and shares)
#   retention_latest       long-term retention at the latest date
#   institutions           institutions (e-mail domains, personal mail left out) and WHO share, latest date of the history
#   latest_kpi             latest value of each KPI, in percent

if (!exists("kpi_history")) source(here::here("R", "shared", "members.R"))

weekly <- history_wide(kpi_history) %>%
  filter(as.integer(history_date - date) %% 7 == 0)   # the weekly dates, not the monthly comparison

# ---- Active members --------------------------------------------------------
kpi_weekly <- weekly %>%
  transmute(week = date, active_count = active, total_user_count = members,
            prop_active = active / members, kpi_met = prop_active >= cfg$target_active)

# ---- Posting activity ------------------------------------------------------
monthly_posters_kpi <- weekly %>%
  transmute(week = date, active_posters = posting, total_users = members,
            prop_active_posters = posting / members)

# ---- Engagement levels -----------------------------------------------------
engagement_weekly <- bind_rows(lapply(seq_len(nrow(weekly)), function(i) {
  history_levels(weekly[i, ], "engaged_", engagement_levels) %>%
    mutate(week = weekly$date[i], share = n / sum(n)) %>%
    rename(users = n)
}))

# ---- Long-term retention (latest date) -------------------------------------
# No row when no account is old enough yet: the page then shows a note
ret <- kpi_history %>% filter(population == "all", measure %in% c("retention_base", "retained"))
ret_value <- function(m) if (any(ret$measure == m)) ret$value[ret$measure == m][1] else NA_real_
retention_latest <- tibble(total = ret_value("retention_base"), retained = ret_value("retained")) %>%
  mutate(share = if_else(!is.na(total) & total > 0, retained / total, NA_real_))

# ---- Institutions (latest date of the history) ------------------------------
institutions        <- institution_summary(today_domains)
institution_count   <- institutions$institutions
institutions_label  <- format_institutions(institution_count)

# Latest values, as percentages
latest_kpi <- list(
  active    = kpi_weekly %>% slice_max(week, n = 1) %>% pull(prop_active) * 100,
  posting   = monthly_posters_kpi %>% slice_max(week, n = 1) %>% pull(prop_active_posters) * 100,
  retention = retention_latest$share * 100,
  engagement_mod_high = engagement_weekly %>%
    filter(week == max(week), level %in% c("High", "Moderate")) %>%
    summarise(s = sum(share)) %>% pull(s) * 100
)
