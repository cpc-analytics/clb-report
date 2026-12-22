# Checks for the shared metric functions, on small made-up data. No data files are read.
# Run from the project root: Rscript tests/test-metrics.R
suppressMessages({library(dplyr); library(tidyr); library(tibble)})
source(here::here("R", "shared", "config.R")); source(here::here("R", "shared", "metrics.R"))
ref <- as.Date("2026-06-30")

# fmt
stopifnot(fmt_n(100000) == "100,000", fmt_n(1234.6) == "1,235", fmt_pct(12.345) == "12.3%", fmt_pct(NA) == "N/A")
stopifnot(is.na(pct_change(5, 0)), abs(pct_change(110, 100) - 10) < 1e-9)

# dates
stopifnot(parse_date_utc("2026-01-02 23:59:59") == as.Date("2026-01-02"))
stopifnot(parse_date_utc(as.POSIXct("2026-01-02 23:59:59", tz = "UTC")) == as.Date("2026-01-02"))

# activity: KPI history (long rows: date, population, measure, key, value)
row <- function(d, pop, v) tibble(date = d, population = pop, measure = names(v), key = "", value = unname(v))
week_vals <- c(members = 10, active = 4, posting = 2, seen_active = 4, seen_dormant = 3, seen_uninterested = 2,
               seen_unknown = 1, engaged_high = 1, engaged_moderate = 2, engaged_barely = 7,
               avg_time_read_min = 12, avg_topics_entered = 3, avg_posts_read = 20, avg_likes_given = 1,
               avg_topics_created = 0.1, avg_posts_created = 0.5, avg_likes_received = 1)
hist <- bind_rows(row(ref, "all", week_vals), row(ref - 30, "all", week_vals / 2),
                  row(ref, "no_secretariat", week_vals), row(ref - 30, "no_secretariat", week_vals),
                  row(ref, "all", c(retention_base = 8, retained = 2)),
                  tibble(date = ref - 91, population = "all", measure = c("members", "domain"),
                         key = c("", "x.org"), value = c(9, 9)))
w <- history_wide(hist)
stopifnot(identical(w$date, c(ref - 30, ref)), w$active[2] == 4)   # quarter-end row left out
stopifnot(nrow(history_wide(hist, weekly_only = FALSE)) == 3)
# a quarter-end that is also a weekly date repeats "members": still one row, no list columns
dup <- bind_rows(hist, tibble(date = ref, population = "all", measure = "members", key = "", value = 10))
stopifnot(nrow(history_wide(dup)) == 2, is.numeric(history_wide(dup)$members))
lv <- history_levels(w[2, ], "seen_", activity_levels)
stopifnot(identical(lv$level, c("Active", "Dormant", "Uninterested", "Unknown")), identical(lv$n, c(4L, 3L, 2L, 1L)))
stopifnot(!"Unknown" %in% history_levels(w[2, ], "engaged_", engagement_levels)$level)
tabs <- build_monthly_tables(hist, "all", ref, ref - 30)
stopifnot(tabs$metrics[[2]][1] == "12.0", tabs$metrics[[3]][1] == "6.0", nrow(tabs$activity) == 5)
stopifnot(identical(build_monthly_tables(hist, "no_secretariat", ref, ref - 30)$metrics$`Monthly Change`[1],
                    fmt_change(0)))
stopifnot(inherits(try(build_monthly_tables(hist, "all", ref, ref - 7), silent = TRUE), "try-error"))

# the history query's settings (written as 90 /* active_days */) are the report settings, at every use
sql <- grep("^\\s*--", readLines(here::here("queries", "kpi-history.sql")), value = TRUE, invert = TRUE)
setting <- function(name) {
  m <- regmatches(sql, regexpr(paste0("[^ (]+ /\\* ", name, " \\*/"), sql))
  v <- unique(gsub("'", "", sub(" .*", "", m)))
  stopifnot(length(v) == 1)   # used, and the same value everywhere
  v
}
stopifnot(setting("secretariat_group") == cfg$secretariat_group,
          as.integer(setting("active_days")) == cfg$active_days,
          as.integer(setting("dormant_days")) == cfg$dormant_days,
          as.integer(setting("window_days")) == cfg$posting_days,
          as.integer(setting("engagement_days")) == cfg$engagement_days,
          as.integer(setting("engagement_high")) == cfg$engagement_high,
          as.integer(setting("engagement_moderate")) == cfg$engagement_moderate,
          as.integer(setting("retention_days")) == cfg$retention_window_days,
          as.integer(setting("retention_gap_days")) == cfg$retention_gap_days,
          as.integer(setting("weeks")) * 7 >= cfg$trend_window_days,
          as.integer(setting("first_year")) == cfg$history_first_year)
stopifnot(!any(grepl("(^|[^:]):[a-z]", sql)))   # no Data Explorer parameters left

# cop counts
mt <- tibble(id = c(1,1,1,2,4,4,4), group_names = c("a","b","trust_level_1","a","c","a","a"))
cc <- cop_membership_counts(1:4, mt, c("a","b"))
stopifnot(all(cc$id == 1:4), identical(cc$n_cops, c(2L,1L,0L,1L)))

# institutions
inst <- institution_summary(tibble(email_domain = c("who.int", "afro.who.int", "x.org"), n = c(1L, 2L, 3L)))
stopifnot(inst$unique_domains == 3, inst$who_members == 3, inst$non_who_members == 3, inst$who_share == 0.5)
# personal mail providers are no institution; case and spaces do not split a domain
stopifnot(count_institutions(c("who.int", "gmail.com", "X.org ", "x.org", "yahoo.com")) == 2)
# members and domains from the history: mail-server prefixes and case removed, domains merged
h <- tibble(date = as.Date("2026-12-15"), population = "all",
            measure = c("members", "members", "domain", "domain", "domain", "groups", "groups"),
            key = c("", "", "Mail.X.org", "x.org", "who.int", "a,b", "c"), value = c(10, 10, 2, 3, 4, 2, 3))
stopifnot(history_members(h, as.Date("2026-12-15")) == 10, is.na(history_members(h, as.Date("2026-01-01"))))
hd <- history_domains(h, as.Date("2026-12-15"))
stopifnot(identical(hd$email_domain, c("who.int", "x.org")), identical(hd$n, c(4L, 5L)))
stopifnot(identical(who_share(hd)$pct, c(4, 5) / 9 * 100))
# members with their groups: one row per member, those in no group included
gm <- group_members(h, as.Date("2026-12-15"))
stopifnot(nrow(gm) == 10, sum(gm$group_names == "a;b", na.rm = TRUE) == 2, sum(is.na(gm$group_names)) == 5,
          is.null(group_members(h, as.Date("2026-01-01"))))

# geo
ip <- tibble(country = c("A","B","C",NA), members = c(2L,1L,1L,1L))
cc <- tibble(COUNTRY = c("A","B","C"), ISO3 = c("AAA","BBB","CCC"), who_region = c("R1","R1",NA))
g <- summarise_geo(ip, cc)
stopifnot(g$n_countries == 2, g$n_regions == 1, g$region_summary$n_members == 3, nrow(g$user_counts) == 3)
# category roll-up: a category plus every subcategory below it, repeated tree rows counted once
tree <- tibble(Category_Id = c(1, 2, 2, 3, 4, 5), Parent_Category_Id = c(NA, 1, 1, 2, NA, 4))
act  <- tibble(Category_Id = c(1, 2, 3, 4, 5, 9), Topics = c(1, 2, 4, 8, 16, 32),
               Posts = c(10, 20, 40, 80, 160, 320), Likes = c(0, 1, 2, 3, 4, 5))
r <- category_rollup(1, tree, act); stopifnot(r$Topics == 7, r$Posts == 70, r$Likes == 3)
r <- category_rollup(3, tree, act); stopifnot(r$Topics == 4)
stopifnot(is.na(category_rollup(99, tree, act)$Topics))
ca <- cop_category_activity(c("a", "b", "c"), c(a = 1, b = 4), tree, act)
stopifnot(identical(ca$Tags, c("a", "b", "c")), ca$Topics[1] == 7, ca$Topics[2] == 24, is.na(ca$Topics[3]))
cat("ALL OK\n")

# KPI card: green at or above the target, white below it or without a value
stopifnot(kpi_class(0.30, 0.3) == "stats-number-green", kpi_class(0.29, 0.3) == "stats-number-white",
          kpi_class(NA, 0.3) == "stats-number-white")
stopifnot(fmt_window(30) == "month", fmt_window(28) == "28 days")
cat("kpi_class OK\n")
