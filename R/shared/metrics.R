# Shared calculation functions. Data in, numbers out, no file access.
# Every page and report calls these so a metric has exactly one definition.
# Settings (windows, thresholds) come from config.R.

library(dplyr)
library(tidyr)
library(tibble)

# ---- Data checks -----------------------------------------------------------

# Names that must never appear in a file the report reads
identifier_pattern <- "^(email|username|user_name|name|full_name|ip|ip_address|registration_ip_address)$"

stop_if_identifiers <- function(df, what = "data") {
  hit <- grep(identifier_pattern, names(df), ignore.case = TRUE, value = TRUE)
  if (length(hit) > 0) {
    stop("Identifier column(s) in ", what, ": ", paste(hit, collapse = ", "),
         ". Run scripts/ingest-data.R and read from data/clean/ only.", call. = FALSE)
  }
  invisible(df)
}

# Stricter check for files with a fixed layout: refuses any column not on the list
stop_if_unexpected <- function(df, allowed, what = "data") {
  extra <- setdiff(names(df), allowed)
  if (length(extra) > 0) {
    stop("Unexpected column(s) in ", what, ": ", paste(extra, collapse = ", "),
         ". Run scripts/ingest-data.R and read from data/clean/ only.", call. = FALSE)
  }
  invisible(df)
}

# ---- Formatting ------------------------------------------------------------

fmt_n <- function(x) {
  formatC(round(x), format = "f", digits = 0, big.mark = ",")
}

# x is already on the 0-100 scale
fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = digits), "%"))
}

fmt_num <- function(x, digits = 1) {
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

# A window of days in page text: "month" at 30 days, otherwise "N days" ("over the past month").
fmt_window <- function(days = cfg$posting_days) if (days == 30) "month" else paste(days, "days")

# Dates, no leading zero. Default is WHO style: "6 October 2026"; abbreviate = TRUE gives
# "6 Oct 2026" (table headers). text = TRUE gives "October 6, 2026" for running text.
fmt_date <- function(d, abbreviate = FALSE, text = FALSE) {
  d <- as.Date(d)
  day <- as.integer(format(d, "%d"))
  if (text) return(paste0(format(d, "%B"), " ", day, ", ", format(d, "%Y")))
  paste(day, format(d, if (abbreviate) "%b" else "%B"), format(d, "%Y"))
}

# Signed percentage change for tables: "+4.4%", "-0.7%", "N/A"
fmt_change <- function(x, digits = 1) {
  ifelse(is.na(x), "N/A",
         paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = digits), "%"))
}

# Percentage change, 0-100 scale. NA when the baseline is missing or zero.
pct_change <- function(new, old) {
  ifelse(is.na(old) | old == 0, NA_real_, (new - old) / old * 100)
}

# ---- Dates -----------------------------------------------------------------

# Calendar date of a timestamp, in UTC
parse_date_utc <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  as.Date(lubridate::parse_date_time(x, orders = c("ymd HMS", "ymd HM", "ymd"),
                                     tz = "UTC", quiet = TRUE))
}

# ---- Members ---------------------------------------------------------------

# Members on a date of the kpi-history query (accounts that existed then). The one count for the
# Overview and the M&E page. NA when the date is not in the history.
history_members <- function(history, date) {
  v <- history$value[history$date == date & history$population == "all" & history$measure == "members" &
                       (is.na(history$key) | history$key == "")]
  if (length(v) == 0) NA_integer_ else as.integer(v[1])
}

# E-mail domain as counted: lower case, without common mail-server prefixes
clean_domain <- function(d) {
  d <- stringr::str_remove_all(tolower(trimws(d)), "^mail\\.|^smtp\\.|^webmail\\.")
  ifelse(is.na(d) | d == "", NA_character_, d)
}

is_who_domain <- function(domain) {
  !is.na(domain) & (domain == cfg$who_domain | endsWith(domain, paste0(".", cfg$who_domain)))
}

# Members per e-mail domain on a date (quarter-ends and the latest date), as email_domain, n
history_domains <- function(history, date) {
  history %>%
    filter(date == !!date, population == "all", measure == "domain", !is.na(key), key != "") %>%
    distinct(key, .keep_all = TRUE) %>%
    mutate(email_domain = clean_domain(key)) %>%
    filter(!is.na(email_domain)) %>%
    group_by(email_domain) %>%
    summarise(n = as.integer(sum(value)), .groups = "drop")
}

# One row per member on a date (quarter-ends and the latest date) with the groups they were in:
# id and group_names (";"-separated, NA for none). The history holds counts per combination of
# groups, never who is in which group, so the ids are numbers 1 to members. NULL when the date has
# no group rows (a download from before the query counted them).
group_members <- function(history, date) {
  combos <- history %>%
    filter(date == !!date, population == "all", measure == "groups", !is.na(key), key != "") %>%
    distinct(key, .keep_all = TRUE)
  if (nrow(combos) == 0) return(NULL)
  total <- history_members(history, date)
  groups <- rep(gsub(",", ";", combos$key), as.integer(combos$value))
  if (is.na(total) || total < length(groups)) {
    stop("kpi-history on ", date, ": more members in groups than members. Download the query again.", call. = FALSE)
  }
  tibble(id = seq_len(total), group_names = c(groups, rep(NA_character_, total - length(groups))))
}

# ---- Activity (KPI history) ------------------------------------------------

# The kpi-history query (queries/kpi-history.sql) as one row per date, measures in columns.
# `population` is "all" or "no_secretariat". Only the weekly dates (and the date a month before the
# latest), not the quarter-ends, unless `weekly_only` is FALSE.
history_wide <- function(history, population = "all", weekly_only = TRUE) {
  out <- history %>%
    filter(population == !!population, is.na(key) | key == "") %>%
    distinct(date, measure, .keep_all = TRUE) %>%   # a quarter-end can also be a weekly date
    select(date, measure, value) %>%
    pivot_wider(names_from = measure, values_from = value) %>%
    arrange(date)
  if (weekly_only) out <- out %>% filter(!is.na(.data[["active"]]))
  out
}

# Counts per level, in level order, from history columns named <prefix><level in lower case>.
# An "Unknown" row is added only if present.
history_levels <- function(row, prefix, levels) {
  n <- vapply(levels, function(l) as.integer(row[[paste0(prefix, tolower(l))]]), integer(1))
  unknown <- paste0(prefix, "unknown")
  if (unknown %in% names(row) && isTRUE(row[[unknown]] > 0)) {
    levels <- c(levels, "Unknown"); n <- c(n, as.integer(row[[unknown]]))
  }
  tibble(level = levels, n = unname(n))
}

# ---- Communities -----------------------------------------------------------

# Number of Communities of Practice each member belongs to (0 included).
# `member_tags` has one row per member and tag (id, group_names), with parent tags already
# added for subgroup holders; only tags listed in cop_tags count.
cop_membership_counts <- function(ids, member_tags, cop_tags) {
  per_member <- member_tags %>%
    filter(group_names %in% cop_tags) %>%
    distinct(id, group_names) %>%
    count(id, name = "n_cops")

  tibble(id = unique(ids)) %>%
    left_join(per_member, by = "id") %>%
    mutate(n_cops = coalesce(n_cops, 0L))
}

# Member-tag pairs, one row per member and group tag (from group_members())
member_tags <- function(df) {
  df %>%
    select(id, group_names) %>%
    separate_rows(group_names, sep = ";") %>%
    filter(!is.na(group_names), trimws(group_names) != "")
}

# Add every ancestor tag (parent, grandparent, ... from `parent_lookup`: Tags, Parent_Tag) for each
# tag a member holds. A member who holds a tag and its ancestor is counted once per tag.
expand_member_tags <- function(tags, parent_lookup) {
  links <- parent_lookup %>%
    filter(!is.na(Parent_Tag), Parent_Tag != "") %>%
    distinct(Tags, Parent_Tag)
  out <- tags %>%
    filter(!is.na(group_names), group_names != "") %>%
    distinct(id, group_names)
  step <- out
  repeat {
    step <- step %>%
      inner_join(links, by = c("group_names" = "Tags")) %>%
      transmute(id, group_names = Parent_Tag) %>%
      distinct() %>%
      anti_join(out, by = c("id", "group_names"))   # stops at the top, and on a loop
    if (nrow(step) == 0) break
    out <- bind_rows(out, step)
  }
  out
}

# Members in two or more top-level CoPs, with the roll-up of the Communities page.
# `df` is group_members(); the denominator is every member, those in no CoP included.
cross_community <- function(df, parent_lookup, top_cop_tags) {
  counts <- cop_membership_counts(df$id, expand_member_tags(member_tags(df), parent_lookup), top_cop_tags)
  tibble(total = nrow(counts), multi = sum(counts$n_cops >= 2),
         share = if (nrow(counts) > 0) mean(counts$n_cops >= 2) * 100 else NA_real_)
}

# ---- Institutions and geography --------------------------------------------

# "N+" rounded down to a multiple of institutions_round_down_to; exact count below that
format_institutions <- function(n) {
  step <- cfg$institutions_round_down_to
  if (n < step) as.character(n) else paste0(floor(n / step) * step, "+")
}

# Institutions: distinct e-mail domains, personal mail providers (cfg$personal_email_domains) left out.
# Subdomains of one organisation count separately. The one definition for every page.
count_institutions <- function(domains) {
  d <- unique(tolower(trimws(domains)))
  sum(!is.na(d) & !d %in% cfg$personal_email_domains)
}

# `domains` is history_domains(): email_domain, n
institution_summary <- function(domains) {
  who <- sum(domains$n[is_who_domain(domains$email_domain)])
  total <- sum(domains$n)
  tibble(
    institutions    = count_institutions(domains$email_domain),
    unique_domains  = n_distinct(domains$email_domain),
    who_members     = who,
    non_who_members = total - who,
    who_share       = if (total > 0) who / total else NA_real_
  )
}

# Country counts and WHO region summary from the country file (one row per country: `country`,
# `members`) joined to the region lookup (COUNTRY, ISO3, who_region).
summarise_geo <- function(countries, country_codes) {
  countries <- countries %>%
    rename(COUNTRY = country) %>%
    left_join(country_codes, by = "COUNTRY") %>%
    rename(iso_3_code = ISO3)

  with_region <- countries %>% filter(!is.na(COUNTRY), !is.na(who_region))

  countries_per_region <- with_region %>%
    distinct(COUNTRY, who_region) %>%
    count(who_region, name = "n_countries")
  members_per_region <- with_region %>%
    count(who_region, wt = members, name = "n_members")

  list(
    countries      = countries,
    n_countries    = n_distinct(with_region$COUNTRY),
    n_regions      = n_distinct(with_region$who_region),
    region_summary = full_join(countries_per_region, members_per_region, by = "who_region") %>%
      arrange(desc(n_members)),
    user_counts    = countries %>%
      filter(!is.na(iso_3_code)) %>%
      group_by(iso_3_code, COUNTRY) %>%
      summarise(user_count = sum(members), .groups = "drop")
  )
}

# Percent of members and of countries per region, regions ordered by their share of members
region_shares <- function(region_summary) {
  region_summary %>%
    mutate(pct_members   = n_members / sum(n_members) * 100,
           pct_countries = n_countries / sum(n_countries) * 100,
           who_region    = forcats::fct_reorder(who_region, pct_members, .desc = TRUE))
}

# ---- Month-over-month tables -----------------------------------------------

# Two-date comparison of level counts with change column and total row.
# c1 and c2 come from history_levels(); labels maps level -> display name.
compare_levels <- function(c1, c2, labels, date1, date2) {
  out <- full_join(c1, c2, by = "level", suffix = c("_1", "_2")) %>%
    mutate(across(c(n_1, n_2), ~ coalesce(.x, 0L)))
  out <- bind_rows(out, tibble(level = "Total", n_1 = sum(out$n_1), n_2 = sum(out$n_2)))
  out %>%
    mutate(
      Category = ifelse(level %in% names(labels), unname(labels[level]), level),
      Change   = fmt_change(pct_change(n_1, n_2))
    ) %>%
    select(Category, n_1, n_2, Change) %>%
    setNames(c("Category", fmt_date(date1, TRUE), fmt_date(date2, TRUE), "Monthly Change"))
}

# Average activity per member in the month before each of two dates, with change. `r1`, `r2`:
# rows of history_wide().
compare_averages <- function(r1, r2, date1, date2) {
  measures <- c(`Time spent (mins)` = "avg_time_read_min", `Topics entered` = "avg_topics_entered",
                `Posts read` = "avg_posts_read", `Likes given` = "avg_likes_given",
                `Topics created` = "avg_topics_created", `Posts created` = "avg_posts_created",
                `Likes received` = "avg_likes_received")
  a1 <- vapply(measures, function(m) as.numeric(r1[[m]]), numeric(1), USE.NAMES = FALSE)
  a2 <- vapply(measures, function(m) as.numeric(r2[[m]]), numeric(1), USE.NAMES = FALSE)
  tibble(
    `Metric (AVG)` = names(measures),
    v1             = fmt_num(a1),
    v2             = fmt_num(a2),
    Change         = fmt_change(pct_change(a1, a2))
  ) %>%
    setNames(c("Metric (AVG)", fmt_date(date1, TRUE), fmt_date(date2, TRUE), "Monthly Change"))
}

# The three tables of the Engagement section for one population ("all" or "no_secretariat"):
# the latest date against the date a month earlier.
build_monthly_tables <- function(history, population, date1, date2) {
  h  <- history_wide(history, population)
  r1 <- h[h$date == date1, ]
  r2 <- h[h$date == date2, ]
  if (nrow(r1) != 1 || nrow(r2) != 1) {
    stop("kpi-history has no ", population, " values for ", date1, " and ", date2, call. = FALSE)
  }
  list(
    metrics = compare_averages(r1, r2, date1, date2),
    activity = compare_levels(
      history_levels(r1, "seen_", activity_levels),
      history_levels(r2, "seen_", activity_levels),
      labels = c(), date1, date2),
    engagement = compare_levels(
      history_levels(r1, "engaged_", engagement_levels),
      history_levels(r2, "engaged_", engagement_levels),
      labels = engagement_labels, date1, date2)
  )
}

# Engagement levels of the latest date, in percent, with readable names
engagement_level_shares <- function(engagement_weekly) {
  engagement_weekly %>%
    filter(week == max(week)) %>%
    mutate(pct = share * 100,
           Category = factor(recode(level, High = "Highly engaged", Moderate = "Moderately engaged",
                                    Barely = "Barely engaged"),
                             levels = c("Highly engaged", "Moderately engaged", "Barely engaged")))
}

# WHO and other members, as percent of members with a known e-mail domain. `domains` is
# history_domains(): email_domain, n
who_share <- function(domains) {
  domains %>%
    mutate(domain = factor(ifelse(is_who_domain(email_domain), "WHO Members", "Non-WHO Members"),
                           levels = c("WHO Members", "Non-WHO Members"))) %>%
    count(domain, wt = n, name = "n") %>%
    mutate(pct = n / sum(n) * 100)
}

# Topics, posts and likes of one forum category and every subcategory below it.
# `tree` needs Category_Id and Parent_Category_Id (repeated rows are fine);
# `activity` needs Category_Id, Topics, Posts, Likes. NA when the category is unknown.
category_rollup <- function(category_id, tree, activity) {
  cats <- distinct(tree, Category_Id, Parent_Category_Id)
  if (!category_id %in% cats$Category_Id) {
    return(tibble(Topics = NA_real_, Posts = NA_real_, Likes = NA_real_))
  }
  ids <- category_id
  repeat {
    new <- setdiff(cats$Category_Id[cats$Parent_Category_Id %in% ids], ids)
    if (length(new) == 0) break
    ids <- c(ids, new)
  }
  activity %>%
    filter(Category_Id %in% ids) %>%
    summarise(across(c(Topics, Posts, Likes), ~ sum(.x, na.rm = TRUE)))
}

# One row per CoP tag with its category roll-up. `categories` maps tag to Category_Id.
cop_category_activity <- function(tags, categories, tree, activity) {
  rows <- lapply(tags, function(tag) {
    id <- unname(categories[tag])
    out <- if (is.na(id)) tibble(Topics = NA_real_, Posts = NA_real_, Likes = NA_real_)
           else category_rollup(id, tree, activity)
    bind_cols(tibble(Tags = tag), out)
  })
  bind_rows(rows)
}

# Card color class: green when the value meets the target
kpi_class <- function(value, target) {
  if (!is.na(value) && value >= target) "stats-number-green" else "stats-number-white"
}
