# M&E calculations: quarter values, growth, institutions, regions, targets and the forum query.
# Data in, numbers out. Shared measures (institutions, 2+ communities, regions) come from metrics.R.

library(dplyr)
library(tibble)
library(lubridate)
library(tidyr)

# Compound growth rate per period: (end / begin)^(1 / n) - 1. NA without a positive begin value.
cqgr <- function(end, begin, n) {
  ifelse(is.na(begin) | is.na(end) | begin <= 0, NA_real_, (end / begin)^(1 / n) - 1)
}

# Values of each closed quarter, from the KPI history at quarter-end:
#   members       accounts at quarter-end (the member definition of the Overview)
#   institutions  all distinct e-mail domains, personal mail included (the KPI is institutions_affiliated)
#   domains       list column: members per e-mail domain (counts only, no member data)
# `extra` is a function of group_members() returning one row of further values (the cross-community
# counts); it runs when the history has group counts at that quarter-end.
# `quarters` comes from history_quarters().
me_quarter_values <- function(quarters, history, extra = NULL) {
  ok <- which(quarters$status == "ok")
  rows <- lapply(ok, function(i) {
    end <- quarters$quarter_end[i]
    domains <- history_domains(history, end)
    out <- tibble(.i = i, members = history_members(history, end),
                  institutions = nrow(domains), domains = list(domains))
    groups <- if (is.null(extra)) NULL else group_members(history, end)
    if (!is.null(groups)) out <- bind_cols(out, extra(groups))
    out
  })
  values <- bind_rows(rows)
  if (nrow(values) == 0) values <- tibble(.i = integer(), members = integer(), institutions = integer(),
                                          domains = list())
  quarters %>%
    mutate(.i = row_number()) %>%
    left_join(values, by = ".i") %>%
    select(-.i)
}

# Growth per quarter. `members` has one row per quarter in order (NA where not measured).
#   change          members minus the previous quarter's
#   growth_q        CQGR over one quarter (the quarter's growth rate)
#   begin_members   members n quarters earlier, for the trailing CQGR
#   cqgr_n          CQGR over the latest n quarters (geometric mean of the quarterly rates)
me_growth <- function(members, n = cfg$me_cqgr_quarters) {
  members %>%
    mutate(
      prev_members  = lag(members, 1),
      change        = members - prev_members,
      growth_q      = cqgr(members, prev_members, 1),
      begin_quarter = lag(quarter, n),
      begin_members = lag(members, n),
      cqgr_n        = cqgr(members, begin_members, n)
    )
}

# Projection from the latest quarter that has a trailing CQGR: members x (1 + rate)^k.
# Returns NULL when no quarter qualifies.
me_projection <- function(growth, horizon = cfg$me_projection_quarters) {
  base <- growth %>% filter(!is.na(cqgr_n), !is.na(members)) %>% slice_tail(n = 1)
  if (nrow(base) == 0 || horizon < 1) return(NULL)
  starts <- seq(floor_date(base$quarter_end + 1, "quarter"), by = "quarter", length.out = horizon)
  tibble(
    quarter     = quarter_label(starts),
    quarter_end = quarter_end(starts),
    k           = seq_len(horizon),
    rate        = base$cqgr_n,
    from        = base$quarter,
    projected   = base$members * (1 + base$cqgr_n)^k
  )
}

# GitHub and WordPress figures per closed quarter, for the Engagement and reach rows: source,
# quarter, measure, value. `github` comes from read_github() (its quarter-end rows), `wordpress`
# from read_tool_figures("WordPress") (a measure entered twice for a quarter is added up; pageviews
# per visitor is worked out from the two totals).
me_platform_quarters <- function(github = NULL, wordpress = NULL, events = NULL, until = Sys.Date()) {
  gh <- if (is.null(github)) NULL else github %>%
    filter(date == quarter_end(date)) %>%
    distinct(date, measure, .keep_all = TRUE) %>%
    transmute(source = "GitHub", quarter = quarter_label(date), measure, value = as.numeric(value))
  wp <- if (is.null(wordpress)) NULL else wordpress %>%
    group_by(quarter, measure) %>%
    summarise(value = sum(value), .groups = "drop") %>%
    mutate(source = "WordPress", .before = 1)
  if (!is.null(wp) && all(c("Visitors", "Pageviews") %in% wp$measure)) {
    ratio <- wp %>%
      filter(measure %in% c("Visitors", "Pageviews")) %>%
      tidyr::pivot_wider(names_from = measure, values_from = value) %>%
      filter(!is.na(Visitors), !is.na(Pageviews), Visitors > 0) %>%
      transmute(source, quarter, measure = "Pageviews per visitor", value = Pageviews / Visitors)
    wp <- bind_rows(wp, ratio)
  }
  # events of closed quarters: how many, and attendances added up (events without a figure count 0)
  ev <- if (is.null(events)) NULL else events %>%
    filter(quarter_end(date) < until) %>%
    mutate(quarter = quarter_label(date)) %>%
    group_by(quarter) %>%
    summarise(events = n(), attendances = sum(attended, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_longer(c(events, attendances), names_to = "measure", values_to = "value") %>%
    mutate(source = "Events", .before = 1)
  out <- bind_rows(gh, wp, ev)
  if (nrow(out) == 0) NULL else out
}

# Indicators of each platform, in order: measure, indicator name, unit, note. WordPress measures not
# listed here are shown under their own name.
me_platform_rows <- list(
  GitHub = tribble(
    ~measure, ~indicator, ~unit, ~format, ~note,
    "repositories", "GitHub repositories", "repositories", "n",
      "Public repositories of the WHO-Collaboratory organisation at quarter-end; site, sign-in and profile repositories left out (github_exclude in R/shared/config.R).",
    "stars", "GitHub stars", "stars", "n", "Stars at quarter-end; stars removed since are not counted. Past quarters need a GitHub token.",
    "forks", "GitHub forks", "forks", "n", "Forks at quarter-end; forks removed since are not counted.",
    "contributors", "GitHub contributors", "people", "n", "People with at least one commit in the quarter (main branches).",
    "active_repositories", "Active GitHub repositories", "repositories", "n", "Repositories with at least one commit in the quarter.",
    "commits", "GitHub commits", "commits", "n", "Commits in the quarter (main branches)."),
  WordPress = tribble(
    ~measure, ~indicator, ~unit, ~format, ~note,
    "Visitors", "WordPress visitors", "visitors", "n",
      "Total visitors in the quarter, from Koko Analytics (M&E data template). Tracking starts 22 Jan 2026, so Q1 2026 is partial.",
    "Pageviews", "WordPress pageviews", "pageviews", "n", "Total pageviews in the quarter, from Koko Analytics (M&E data template).",
    "Pageviews per visitor", "WordPress pageviews per visitor", "pageviews", "dec1", "Pageviews divided by visitors.",
    "Visitors from sign-in page", "WordPress visitors from the sign-in page", "visitors", "n",
      "Visitors referred by whocollaboratory.b2clogin.com: mostly members arriving after signing in.",
    "Visitors from other websites", "WordPress visitors from other websites", "visitors", "n",
      "Visitors referred by any other website (LinkedIn, Google, WHO sites, Teams...), not the sign-in page or collaboratory.who.int.",
    "Posts published", "WordPress posts published", "posts", "n", "Posts published in the quarter (M&E data template)."),
  Events = tribble(
    ~measure, ~indicator, ~unit, ~format, ~note,
    "events", "Events held", "events", "n",
      "Events, webinars and meetings in the quarter, from the M&E data template (Events and webinars).",
    "attendances", "Event attendances", "attendances", "n",
      "Attendees added up over the quarter's events; a person at two events counts twice, events without a figure count 0.")
)

# Quarterly values of every measured indicator, as numbers: one row per indicator with its source and
# unit, one column per closed quarter (NA where not measured). `growth` is me_growth() of
# me_quarter_values() (with the cross-community columns); `region_values` from me_region_values()
# (NULL without a country file); `forum_res` the forum query of resources shared (NULL until
# downloaded); `platforms` the GitHub and WordPress figures from me_platform_quarters() (NULL until
# there are any). The page formats it with me_table_tracking(); me_excel_download() exports it.
me_tracking <- function(growth, region_values = NULL, forum_res = NULL, platforms = NULL,
                        min_share = cfg$me_region_min_share) {
  q <- growth %>% filter(status != "open")
  if ("domains" %in% names(q)) q <- me_add_affiliated(q)
  # the region target of the latest year with a country file sets the threshold counted
  tg <- me_region_target(region_values)
  if (!is.null(tg)) min_share <- tg$value
  by_q <- function(df, f) {
    vapply(q$quarter, function(x) {
      r <- if (is.null(df)) NULL else df[df$quarter == x, ]
      if (is.null(r) || nrow(r) == 0) NA_real_ else as.numeric(f(r))
    }, numeric(1), USE.NAMES = FALSE)
  }
  col <- function(name) if (name %in% names(q)) as.numeric(q[[name]]) else rep(NA_real_, nrow(q))
  # `data_source` is the short source shown on the page and in the Excel ("Discourse"); `source`, the
  # file each row is read from, stays in the code for reference (the calculation details describe it)
  row <- function(kpi, indicator, source, unit, format, values, note, data_source = "Discourse") {
    tibble(kpi = kpi, indicator = indicator, data_source = data_source,
           source = source, unit = unit, format = format, values = list(values), note = note)
  }
  history_src <- "Forum history (kpi-history query), at quarter-end"
  rows <- bind_rows(
    row("growth", "Members", history_src, "members", "n", col("members"),
        "Accounts at quarter-end (system and placeholder accounts excluded), as on the Overview. Accounts removed since are not counted, so a past quarter can be slightly lower than it was at the time."),
    row("growth", "Net change in members", history_src, "members", "signed", col("change"),
        "Members minus the previous quarter's."),
    row("growth", "Growth on previous quarter", history_src, "% per quarter", "change", col("growth_q") * 100,
        "Compound growth over one quarter."),
    row("growth", sprintf("Average growth per quarter, last %d", cfg$me_cqgr_quarters), history_src, "% per quarter",
        "change", col("cqgr_n") * 100,
        sprintf("Compound growth over the last %d quarters (CQGR); needs %d quarter-ends; drives the projection.",
                cfg$me_cqgr_quarters, cfg$me_cqgr_quarters + 1)),
    row("institutions", "Institutions", "Forum history, e-mail domains at quarter-end", "e-mail domains", "n",
        col("institutions_affiliated"),
        "Distinct e-mail domains, personal mail providers left out (the KPI), as on the Overview, which rounds down; exact here."),
    row("institutions", "All e-mail domains", "Forum history, e-mail domains at quarter-end", "e-mail domains", "n", col("institutions"),
        "Distinct e-mail domains, personal mail providers included; for reference."),
    row("regions", sprintf("WHO regions at %s or more", fmt_pct(min_share, 0)), "Country file, from IP addresses",
        "WHO regions", "regions", by_q(region_values, function(r) sum(r$share >= min_share)),
        "A quarter has a value only if its country file is saved (geo-country_<year>_q<N>.csv); save one IP pull per quarter."),
    row("multi_community", "Members in 2+ communities, %", "Forum history and community tag file", "% of members",
        "pct", col("multi_share"), "Share of all members at quarter-end (the KPI). Group memberships ended since are not counted."),
    row("multi_community", "Members in 2+ communities", "Forum history and community tag file", "members", "n",
        col("multi"), "Past quarters use today's community tag file."),
    if (!is.null(forum_res)) row("resources_shared", "Files and links shared", "Forum query: files and links per day",
                                 "files and links", "n",
                                 by_q(forum_res, function(r) r$files_shared + r$resource_links),
                                 "Discourse only so far: files attached to posts and links to code and data; GitHub repositories and grEPI not counted yet.")
  )
  if (!is.null(platforms)) {
    for (src in names(me_platform_rows)) {
      have <- platforms[platforms$source == src, ]
      if (nrow(have) == 0) next
      known <- me_platform_rows[[src]]
      extra <- setdiff(unique(have$measure), known$measure)
      defs <- bind_rows(known %>% filter(measure %in% have$measure),
                        tibble(measure = extra, indicator = paste(src, tolower(extra)), unit = tolower(extra),
                               format = "n", note = "Entered in the M&E data template."))
      rows <- bind_rows(rows, bind_rows(lapply(seq_len(nrow(defs)), function(i) {
        row("engagement_overall", defs$indicator[i],
            switch(src, GitHub = "GitHub API (scripts/github-stats.R)", Events = "M&E data template, Events and webinars",
                   "M&E data template, Tool figures by quarter"),
            defs$unit[i], defs$format[i], by_q(have[have$measure == defs$measure[i], ], function(r) sum(r$value)),
            defs$note[i], data_source = src)
      })))
    }
  }
  n_regions <- if (is.null(region_values)) NA_integer_ else length(unique(region_values$region))
  list(quarters = q, rows = rows, n_regions = n_regions)
}

# Country file of each quarter: geo-country_<year>_q<N>.csv in data/clean/ (raw name
# output_with_country_<year>_q<N>.csv). The current pull (geo-country.csv) stands in for the
# latest measured quarter when that quarter has no file of its own. Quarters without a file get NA.
me_geo_files <- function(quarters, dir = cfg$dir_clean) {
  own <- file.path(dir, sprintf("geo-country_%d_q%d.csv", year(quarters$quarter_start),
                                quarter(quarters$quarter_start)))
  file <- ifelse(file.exists(own), own, NA_character_)
  current <- file.path(dir, "geo-country.csv")
  measured <- which(quarters$status == "ok")
  if (length(measured) > 0 && file.exists(current)) {
    last <- max(measured)
    if (is.na(file[last])) file[last] <- current
  }
  tibble(quarter = quarters$quarter, file = file,
         source = case_when(is.na(file) ~ NA_character_,
                            file == current ~ "current pull",
                            TRUE ~ "quarter file"))
}

# Members per WHO region for each quarter that has a country file, one row per region.
#   located    members whose country maps to a region (the denominator, as on the Representation page)
#   unlocated  members in the file without a region
#   share      percent of located members
# `files` comes from me_geo_files(); `country_codes` from read_country_codes().
me_region_values <- function(files, country_codes, reader = read_geo) {
  regions <- sort(unique(stats::na.omit(country_codes$who_region)))
  have <- files %>% filter(!is.na(file))
  if (nrow(have) == 0) return(NULL)
  bind_rows(lapply(seq_len(nrow(have)), function(i) {
    g <- summarise_geo(reader(have$file[i]), country_codes)
    counts <- g$region_summary
    members <- counts$n_members[match(regions, counts$who_region)]
    members[is.na(members)] <- 0L
    tibble(quarter = have$quarter[i], source = have$source[i], region = regions,
           members = members, located = sum(members),
           unlocated = sum(g$countries$members) - sum(members),
           share = if (sum(members) > 0) members / sum(members) * 100 else NA_real_)
  }))
}

# Latest quarter's regions under the minimum share
me_region_check <- function(region_values, min_share = cfg$me_region_min_share) {
  if (is.null(region_values)) return(NULL)
  latest <- region_values %>% filter(quarter == last(unique(quarter)))
  list(quarter = latest$quarter[1], source = latest$source[1],
       below = latest$region[latest$share < min_share], n_regions = nrow(latest),
       located = latest$located[1], unlocated = latest$unlocated[1])
}

# Institution behind each e-mail domain. In order: the reference table (columns domain,
# institution; a row also covers the domain's subdomains, the longest match wins), who.int and its
# subdomains, personal mail providers, then the domain itself.
institution_of <- function(domain, reference = NULL) {
  d <- tolower(trimws(domain))
  out <- d
  named <- rep(FALSE, length(d))
  if (!is.null(reference) && nrow(reference) > 0) {
    ref <- tibble(domain = tolower(trimws(reference$domain)), institution = reference$institution) %>%
      distinct(domain, .keep_all = TRUE) %>% arrange(desc(nchar(domain)))
    hit <- vapply(d, function(x) {
      if (is.na(x)) return(NA_integer_)
      m <- which(x == ref$domain | endsWith(x, paste0(".", ref$domain)))
      if (length(m) == 0) NA_integer_ else m[1]
    }, integer(1), USE.NAMES = FALSE)
    out <- ifelse(is.na(hit), out, ref$institution[hit])
    named <- !is.na(hit)
  }
  is_who <- !is.na(d) & (d == cfg$who_domain | endsWith(d, paste0(".", cfg$who_domain)))
  out <- ifelse(!named & is_who, cfg$who_institution_label, out)
  out <- ifelse(!named & !is_who & d %in% cfg$personal_email_domains, cfg$personal_email_label, out)
  out
}

# Members per institution for one quarter, from its domain counts (email_domain, n).
# Personal e-mail is counted apart: it is no institution. `share` is of members with a domain.
me_institution_counts <- function(domains, reference = NULL) {
  domains %>%
    mutate(institution = institution_of(email_domain, reference)) %>%
    group_by(institution) %>%
    summarise(members = sum(n), domains = n(), .groups = "drop") %>%
    mutate(share = members / sum(members) * 100) %>%
    arrange(desc(members), institution)
}

# Top institutions of a quarter, with what was left out
me_top_institutions <- function(domains, n = cfg$me_top_institutions, reference = NULL) {
  counts <- me_institution_counts(domains, reference)
  personal <- counts %>% filter(institution == cfg$personal_email_label)
  list(
    top = counts %>% filter(institution != cfg$personal_email_label) %>% slice_head(n = n),
    personal_members = if (nrow(personal) == 0) 0L else as.integer(personal$members),
    personal_domains = if (nrow(personal) == 0) 0L else as.integer(personal$domains),
    with_domain = sum(counts$members)
  )
}

# Institutions ranked by members for each of the latest quarters with data (personal e-mail left out)
me_institution_ranks <- function(values, quarters_shown = 4, reference = NULL) {
  shown <- values %>% filter(!is.na(institutions)) %>% slice_tail(n = quarters_shown)
  lapply(seq_len(nrow(shown)), function(i) {
    me_institution_counts(shown$domains[[i]], reference) %>%
      filter(institution != cfg$personal_email_label) %>%
      mutate(quarter = shown$quarter[i], rank = row_number())
  }) %>% bind_rows()
}

# Rows for data/reference/domain-institutions.csv. Keeps every row already in the file (the
# institutions someone filled in stay as they are), refreshes the member counts from `domains`
# (email_domain, n) and adds each domain with no institution yet. A new row is pre-filled from
# `seed` when the seed names it; otherwise institution is blank, and a blank row is ignored when
# the report is built. Domains who.int and personal mail providers need no row.
domain_worklist <- function(domains, existing = NULL, seed = NULL, min_members = 1) {
  existing <- if (is.null(existing)) tibble(domain = character(), institution = character()) else
    existing %>% transmute(domain = tolower(trimws(domain)), institution = as.character(institution))
  dm <- domains %>% transmute(domain = tolower(trimws(email_domain)), members = n)
  covered <- institution_of(dm$domain, existing %>% filter(!is.na(institution))) != dm$domain
  fresh <- dm %>%
    filter(!covered, !domain %in% existing$domain, members >= min_members,
           institution_of(domain, NULL) == domain)
  fresh <- fresh %>%
    mutate(institution = if (is.null(seed)) NA_character_ else {
      s <- institution_of(domain, seed); as.character(ifelse(s == domain, NA_character_, s))
    })
  # a subdomain of a new row that is already named needs no row of its own
  under_named <- vapply(fresh$domain, function(x) {
    any(!is.na(fresh$institution) & x != fresh$domain & endsWith(x, paste0(".", fresh$domain)))
  }, logical(1))
  fresh <- fresh[!under_named, ]
  bind_rows(existing, fresh %>% select(domain, institution)) %>%
    left_join(dm, by = "domain") %>%
    mutate(members = coalesce(members, 0L)) %>%
    arrange(!is.na(institution), desc(members), domain)
}

# Target of a metric for the year a quarter falls in ("Q3 2026" -> the 2026 target), with the next
# year's for context. NULL when the metric has no target for that year.
me_target_for <- function(spec, quarter) {
  if (is.null(spec$targets) || length(quarter) != 1 || is.na(quarter)) return(NULL)
  year <- sub("^Q[1-4] ", "", quarter)
  if (!year %in% names(spec$targets)) return(NULL)
  nxt <- as.character(as.integer(year) + 1L)
  list(year = year, value = unname(spec$targets[[year]]),
       next_year = if (nxt %in% names(spec$targets)) nxt,
       next_value = if (nxt %in% names(spec$targets)) unname(spec$targets[[nxt]]))
}

# Status from a yearly target: met when `value` reaches it (`higher_is_better`), else below it
me_target_status <- function(value, tg) {
  if (is.null(tg)) return(list(status = "No target set", tone = "neutral"))
  if (is.na(value)) return(list(status = "Not enough history", tone = "neutral"))
  if (value >= tg$value) list(status = "Target met", tone = "good") else
    list(status = "Below target", tone = "bad")
}

# Institutions as the framework defines them (3 Dec 2026): distinct e-mail domains, personal mail
# providers (cfg$personal_email_domains) left out. `domains` is a quarter's (email_domain, n) table.
me_affiliated_domains <- function(domains) {
  if (is.null(domains) || nrow(domains) == 0) return(NA_integer_)
  as.integer(count_institutions(domains$email_domain))
}

# Adds `institutions_affiliated` (the KPI, as on the Overview) next to `institutions` (all domains)
me_add_affiliated <- function(values) {
  values %>% mutate(institutions_affiliated = vapply(seq_len(n()), function(i) {
    if (is.na(institutions[i])) NA_integer_ else me_affiliated_domains(domains[[i]])
  }, integer(1)))
}

# Region target of the latest quarter's year (10% from 2026); before 2026 there is none and the
# panel still marks regions under the configured minimum
me_region_target <- function(region_values) {
  if (is.null(region_values)) return(NULL)
  me_target_for(me_specs$regions, last(unique(region_values$quarter)))
}

# The comparison every panel makes (18 Nov 2026): the latest quarter against the previous quarter and
# the same quarter a year earlier. Two key figures; "—" where that quarter has no value.
# `fmt` formats the change (a count by default).
me_change_stats <- function(values, column, fmt = me_signed, show = fmt_n) {
  v <- values %>% filter(!is.na(.data[[column]]))
  if (nrow(v) == 0) return(list())
  row <- slice_tail(v, n = 1)
  year_before <- sub("(Q[1-4]) (\\d{4})", "\\1", row$quarter)
  year_before <- paste(year_before, as.integer(sub(".* ", "", row$quarter)) - 1L)
  one <- function(label, ref) {
    if (nrow(ref) == 0) return(list(label = label, value = "\u2014", note = "No data for that quarter yet"))
    list(label = label, value = fmt(row[[column]] - ref[[column]]),
         note = sprintf("%s: %s", ref$quarter, show(ref[[column]])))
  }
  list(one("On previous quarter", if (nrow(v) > 1) v[nrow(v) - 1, ] else v[0, ]),
       one("On a year earlier", filter(v, quarter == year_before)))
}

# Files and links shared per quarter, from the forum-daily query (queries/forum-daily.sql). Counts by
# when things happened, so past quarters are covered directly. Quarters not yet over are left out
# and the latest `quarters_shown` kept. NULL without the download.
me_forum_quarters <- function(daily, today = Sys.Date(), quarters_shown = 8) {
  if (is.null(daily)) return(NULL)
  out <- daily %>%
    filter(measure %in% c("files_shared", "resource_links")) %>%
    mutate(quarter_start = floor_date(as.Date(day), "quarter")) %>%
    group_by(quarter_start, measure) %>%
    summarise(count = sum(count, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = measure, values_from = count, values_fill = 0)
  for (col in c("files_shared", "resource_links")) if (!col %in% names(out)) out[[col]] <- 0
  out <- out %>%
    mutate(quarter = quarter_label(quarter_start)) %>%
    filter(quarter_end(quarter_start) < today) %>%
    arrange(quarter_start) %>%
    slice_tail(n = quarters_shown)
  if (nrow(out) == 0) NULL else out
}

# Activities led by communities of practice (proposed indicator, Connection): events from
# read_events() organised by a community, i.e. not by the Collaboratory Secretariat ("Collaboratory").
me_cop_events <- function(events, until = Sys.Date()) {
  if (is.null(events)) return(NULL)
  out <- events %>%
    filter(!is.na(organised_by), organised_by != "", organised_by != "Collaboratory", quarter_end(date) < until) %>%
    mutate(quarter = quarter_label(date))
  if (nrow(out) == 0) NULL else out
}

# Per closed quarter, in the shape of me_platform_quarters() (source "Communities"): events led by
# communities, communities with at least one event, and attendances added up.
me_cop_quarters <- function(cop) {
  if (is.null(cop)) return(NULL)
  cop %>%
    group_by(quarter) %>%
    summarise(events = n(), communities = n_distinct(organised_by), attendances = sum(attended, na.rm = TRUE),
              .groups = "drop") %>%
    tidyr::pivot_longer(c(events, communities, attendances), names_to = "measure", values_to = "value") %>%
    mutate(source = "Communities", .before = 1)
}

# One measure of one source from me_platform_quarters() (or me_cop_quarters()) as quarter and value,
# oldest first. `fill_zero` adds the quarters between the first and the last without a row as 0 (for
# events: a quarter without an event recorded). NULL without data.
me_platform_series <- function(platforms, src, measure, fill_zero = FALSE) {
  d <- if (is.null(platforms)) NULL else platforms[platforms$source == src & platforms$measure == measure, ]
  if (is.null(d) || nrow(d) == 0) return(NULL)
  key <- function(q) as.integer(substr(q, 4, 7)) * 4 + as.integer(substr(q, 2, 2)) - 1
  d <- d[order(key(d$quarter)), c("quarter", "value")]
  if (fill_zero) {
    k <- seq(min(key(d$quarter)), max(key(d$quarter)))
    all_q <- sprintf("Q%d %d", k %% 4 + 1, k %/% 4)
    d <- tibble(quarter = all_q, value = ifelse(all_q %in% d$quarter, d$value[match(all_q, d$quarter)], 0))
  }
  d
}
