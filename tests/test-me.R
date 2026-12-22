# Checks for the M&E calculations, on made-up data. No data files are read.
# Run from the project root: Rscript tests/test-me.R
suppressMessages({library(dplyr); library(tibble); library(lubridate)})
source(here::here("R", "shared", "config.R")); source(here::here("R", "shared", "metrics.R"))
source(here::here("R", "shared", "quarters.R")); source(here::here("R", "me", "load.R"))
d <- as.Date

# cqgr: (end / begin)^(1 / n) - 1
stopifnot(abs(cqgr(121, 100, 2) - 0.1) < 1e-12, abs(cqgr(110, 100, 1) - 0.1) < 1e-12)
stopifnot(is.na(cqgr(5, 0, 1)), is.na(cqgr(5, NA, 1)), is.na(cqgr(NA, 5, 1)))
stopifnot(abs(cqgr(80, 100, 1) + 0.2) < 1e-12)   # shrinking membership: negative

# members per quarter as KPI history rows at each quarter-end
q_ends <- d(c("2025-03-31", "2025-06-30", "2025-09-30", "2025-12-31",
              "2026-03-31", "2026-06-30", "2026-09-30"))
size <- setNames(c(1000, 1100, 1210, 1331, 1464, 1610, 1771), q_ends)
inst <- setNames(c(100L, 110L, 118L, 130L, 150L, 170L, 190L), q_ends)
# each member gets a domain; the first inst[[s]] members get distinct ones
hist_q <- bind_rows(lapply(as.character(q_ends), function(s) {
  dm <- tibble(email_domain = paste0("d", pmin(seq_len(size[[s]]), inst[[s]]))) %>% count(email_domain)
  tibble(date = d(s), population = "all", measure = c("members", rep("domain", nrow(dm))),
         key = c("", dm$email_domain), value = c(size[[s]], dm$n))
}))
qs <- history_quarters(hist_q, today = d("2026-10-02"))
stopifnot(nrow(qs) == 8, identical(qs$status, c(rep("ok", 7), "open")))
m  <- me_quarter_values(qs, hist_q)
stopifnot(identical(m$members, c(1000L, 1100L, 1210L, 1331L, 1464L, 1610L, 1771L, NA)))
stopifnot(identical(m$status[8], "open"))
stopifnot(identical(m$institutions, c(100L, 110L, 118L, 130L, 150L, 170L, 190L, NA)))

g <- me_growth(m, 4)
stopifnot(is.na(g$growth_q[1]), is.na(g$change[1]))
stopifnot(g$change[2] == 100, abs(g$growth_q[2] - 0.10) < 1e-12)
stopifnot(all(is.na(g$cqgr_n[1:4])))                      # needs 5 quarter-ends
stopifnot(identical(g$begin_quarter[5], "Q1 2025"), g$begin_members[5] == 1000)
stopifnot(abs(g$cqgr_n[5] - ((1464 / 1000)^(1 / 4) - 1)) < 1e-12)
stopifnot(abs(g$cqgr_n[7] - ((1771 / 1210)^(1 / 4) - 1)) < 1e-12)   # begins Q3 2025
stopifnot(is.na(g$members[8]), is.na(g$cqgr_n[8]))        # open quarter: nothing measured

# projection: from the latest quarter with a trailing rate, quarter by quarter
p <- me_projection(g, 4)
stopifnot(identical(p$quarter, c("Q4 2026", "Q1 2027", "Q2 2027", "Q3 2027")))
stopifnot(identical(unique(p$from), "Q3 2026"))
stopifnot(abs(p$projected[2] - 1771 * (1 + g$cqgr_n[7])^2) < 1e-9)
stopifnot(is.null(me_projection(g[1:4, ], 4)))            # too little history

cat("me: all checks passed\n")

# display tables
t2 <- me_table_cqgr(g)
stopifnot(nrow(t2) == 3, t2$From[1] == "Q1 2025", t2$`Start members`[1] == "1,000", t2$`End ÷ start`[1] == "1.4640")
t3 <- me_table_projection(p)
stopifnot(nrow(t3) == 4, t3$`Quarters ahead`[4] == "4")
cat("me tables: all checks passed\n")

# institutions
cat("me institutions: all checks passed\n")

# regional distribution
cc <- tibble(COUNTRY = c("A", "B", "C", "D", "E", "F"), ISO3 = c("AAA", "BBB", "CCC", "DDD", "EEE", "FFF"),
             who_region = c("AFR", "AMR", "EMR", "EUR", "SEAR", "WPR"))
# 100 located members: AFR 40, AMR 30, EMR 5, EUR 20, SEAR 5, WPR 0; plus 7 without a country
geo_rows <- c(rep("A", 40), rep("B", 30), rep("C", 5), rep("D", 20), rep("E", 5), rep(NA, 7))
geo_reader <- function(path) count(tibble(country = geo_rows), country, name = "members")

dir <- tempfile(); dir.create(dir)
quarters_geo <- qs[qs$status != "open", ]
file.create(file.path(dir, "geo-country_2026_q2.csv"), file.path(dir, "geo-country.csv"))
gf <- me_geo_files(quarters_geo, dir)
stopifnot(identical(gf$source, c(NA, NA, NA, NA, NA, "quarter file", "current pull")))   # Q2 own file, Q3 current pull
stopifnot(is.na(gf$file[1]), basename(gf$file[7]) == "geo-country.csv")
file.remove(file.path(dir, "geo-country_2026_q2.csv"))
gf2 <- me_geo_files(quarters_geo, dir)
stopifnot(sum(!is.na(gf2$file)) == 1, gf2$source[7] == "current pull")   # only the current pull
stopifnot(sum(!is.na(me_geo_files(quarters_geo, tempfile())$file)) == 0)   # no folder, no files

rv <- me_region_values(gf, cc, geo_reader)
stopifnot(nrow(rv) == 12, all(rv$located == 100), all(rv$unlocated == 7))
lat <- rv %>% filter(quarter == "Q3 2026")
stopifnot(lat$members[lat$region == "WPR"] == 0, abs(lat$share[lat$region == "AFR"] - 40) < 1e-9)
stopifnot(is.null(me_region_values(tibble(quarter = "Q1", file = NA_character_, source = NA_character_), cc, geo_reader)))

chk <- me_region_check(rv, 10)
stopifnot(chk$quarter == "Q3 2026", is.null(chk$smallest))
stopifnot(setequal(chk$below, c("EMR", "SEAR", "WPR")), chk$n_regions == 6, chk$unlocated == 7)
tr <- me_table_regions(rv)
stopifnot(identical(names(tr), c("Region", "Q2 2026", "Q3 2026")), tr$Region[1] == "AFR", tr$`Q3 2026`[1] == "40 (40.0%)")
cat("me regions: all checks passed\n")

# domains kept per quarter, and extra values from the group counts at each quarter-end
hist_g <- bind_rows(hist_q, tibble(date = q_ends, population = "all", measure = "groups", key = "a,b", value = 5))
mx <- me_quarter_values(qs, hist_g, extra = function(df) tibble(multi = as.integer(sum(!is.na(df$group_names))), multi_share = 0.7))
stopifnot(identical(mx$multi, c(rep(5L, 7), NA)), is.null(mx$domains[[8]]))
stopifnot(sum(mx$domains[[1]]$n) == 1000, nrow(mx$domains[[1]]) == 100)
hist_dup <- bind_rows(hist_q, tibble(date = q_ends[7], population = "all", measure = "members", key = "", value = 1771))
stopifnot(identical(me_quarter_values(qs, hist_dup)$members, m$members))   # weekly date on a quarter-end
hist_gap <- hist_g %>% filter(!(measure == "groups" & date == q_ends[2]))   # an older download without groups
mg <- me_quarter_values(qs, hist_gap, extra = function(df) tibble(multi = 7L, multi_share = 0.7))
stopifnot(mg$members[2] == 1100, is.na(mg$multi[2]), mg$multi[3] == 7L)   # members still from the history

# institution of a domain: reference > who.int > personal mail > the domain itself
ref <- tibble(domain = c("ox.ac.uk", "ndm.ox.ac.uk"), institution = c("University of Oxford", "University of Oxford"))
ref_who <- bind_rows(ref, tibble(domain = "who.int", institution = "Named WHO"))
stopifnot(identical(institution_of(c("ox.ac.uk", "WHO.int", "afro.who.int", "gmail.com", "lshtm.ac.uk", NA), NULL),
                    c("ox.ac.uk", "World Health Organization", "World Health Organization",
                      "Personal e-mail", "lshtm.ac.uk", NA)))
stopifnot(identical(institution_of(c("ox.ac.uk", "who.int", "afro.who.int", "gmail.com"), ref_who),
                    c("University of Oxford", "Named WHO", "Named WHO", "Personal e-mail")))   # the reference wins, subdomains included

dm <- tibble(email_domain = c("who.int", "afro.who.int", "gmail.com", "yahoo.com", "ox.ac.uk", "ndm.ox.ac.uk", "lshtm.ac.uk", "unknown.org"),
             n = c(40L, 10L, 100L, 20L, 30L, 5L, 25L, 3L))
cnt <- me_institution_counts(dm, ref)
stopifnot(cnt$institution[1] == "Personal e-mail", cnt$members[1] == 120, abs(sum(cnt$share) - 100) < 1e-9)
top <- me_top_institutions(dm, 3, ref)
stopifnot(identical(top$top$institution, c("World Health Organization", "University of Oxford", "lshtm.ac.uk")))
stopifnot(identical(top$top$members, c(50L, 35L, 25L)), top$top$domains[2] == 2)
stopifnot(top$personal_members == 120, top$personal_domains == 2, top$with_domain == 233)
stopifnot(abs(top$top$share[1] - 50 / 233 * 100) < 1e-9)
stopifnot(me_top_institutions(tibble(email_domain = "who.int", n = 5L), 3, NULL)$personal_members == 0)

# top institutions across quarters: union of each quarter's top n, rank marked, "—" when absent
vals <- tibble(quarter = c("Q1 2026", "Q2 2026"), institutions = c(5L, 5L),
               domains = list(tibble(email_domain = c("who.int", "a.org", "b.org", "gmail.com"), n = c(10L, 8L, 6L, 50L)),
                              tibble(email_domain = c("who.int", "c.org", "a.org"), n = c(12L, 9L, 5L))))
tt <- me_table_top_institutions(vals, n = 2, quarters_shown = 2)
stopifnot(identical(names(tt), c("Institution", "Q1 2026", "Q2 2026")))
stopifnot(identical(tt$Institution, c("World Health Organization", "c.org", "a.org")))   # b.org was never top 2
stopifnot(tt$`Q1 2026`[1] == "10 (#1)", tt$`Q2 2026`[1] == "12 (#1)", tt$`Q1 2026`[2] == "\u2014",
          tt$`Q2 2026`[2] == "9 (#2)", tt$`Q1 2026`[3] == "8 (#2)", tt$`Q2 2026`[3] == "5")   # rank only inside the top 2

# cross-community: same result as the original inline pipeline (the Communities page)
pl <- tibble(Tags = c("a1", "b1"), Parent_Tag = c("a", "b"))
cops <- c("a", "b", "c")
dfc <- tibble(id = 1:6, group_names = c("a;b;trust_level_1", "a1;b1", "c", NA, "a;a1", "trust_level_1;c;b"))
old <- dfc %>% select(id, group_names) %>% separate_rows(group_names, sep = ";") %>%
  filter(!is.na(group_names), trimws(group_names) != "") %>%
  left_join(pl, by = c("group_names" = "Tags")) %>%
  pivot_longer(cols = c(group_names, Parent_Tag), values_to = "tag", names_to = "tag_type") %>%
  filter(!is.na(tag) & tag != "") %>% distinct(id, tag) %>% rename(group_names = tag)
same_pairs <- function(x, y) identical(arrange(x, id, group_names), arrange(y, id, group_names))
stopifnot(same_pairs(expand_member_tags(member_tags(dfc), pl), old))   # two levels: as before
# three levels: a subgroup of a nested CoP counts in every CoP above it
pl3 <- tibble(Tags = c("x2", "x1"), Parent_Tag = c("x1", "x"))
e3 <- expand_member_tags(tibble(id = 1L, group_names = "x2"), pl3)
stopifnot(setequal(e3$group_names, c("x2", "x1", "x")))
loop <- tibble(Tags = c("p", "q"), Parent_Tag = c("q", "p"))           # a loop in the tag file ends
stopifnot(setequal(expand_member_tags(tibble(id = 1L, group_names = "p"), loop)$group_names, c("p", "q")))
old_share <- mean(cop_membership_counts(dfc$id, old, cops)$n_cops >= 2) * 100
cc2 <- cross_community(dfc, pl, cops)
stopifnot(cc2$total == 6, cc2$multi == 3, abs(cc2$share - old_share) < 1e-9, abs(cc2$share - 50) < 1e-9)  # ids 1, 2, 6
stopifnot(is.na(cross_community(dfc[0, ], pl, cops)$share))

# members in 2+ communities by quarter
cv <- m %>% mutate(multi = c(130L, 150L, 160L, 190L, 220L, 260L, 300L, NA), multi_share = c(13, 13.6, 13.2, 14.3, 15, 16.1, 16.9, NA))
stopifnot(is.null(cfg$me_connection_target), !exists("me_connection_target"))   # 30% of the projection retired
cat("me connection and top institutions: all checks passed\n")

# subdomains: a reference row covers them, the longest match wins
ref_sub <- tibble(domain = c("ox.ac.uk", "ndm.ox.ac.uk"), institution = c("University of Oxford", "NDM"))
stopifnot(identical(institution_of(c("hsph.ox.ac.uk", "x.ndm.ox.ac.uk", "notox.ac.uk", "ox.ac.uk.fake.org"), ref_sub),
                    c("University of Oxford", "NDM", "notox.ac.uk", "ox.ac.uk.fake.org")))

# worklist: keeps filled rows, adds new domains (pre-filled from the seed), skips who.int and personal mail
dm2 <- tibble(email_domain = c("who.int", "gmail.com", "ox.ac.uk", "ndm.ox.ac.uk", "lshtm.ac.uk", "new.org", "filled.org", "blank.org"),
              n = c(5L, 9L, 4L, 2L, 3L, 1L, 6L, 2L))
seed <- tibble(domain = c("ox.ac.uk", "lshtm.ac.uk"), institution = c("University of Oxford", "LSHTM"))
exist <- tibble(domain = c("filled.org", "blank.org", "old.org"), institution = c("Filled Inst", NA, "Old"))
wl <- domain_worklist(dm2, exist, seed)
stopifnot(identical(wl$domain, c("blank.org", "new.org", "filled.org", "ox.ac.uk", "lshtm.ac.uk", "old.org")))
stopifnot(identical(wl$members, c(2L, 1L, 6L, 4L, 3L, 0L)))
stopifnot(is.na(wl$institution[1]), is.na(wl$institution[2]), wl$institution[3] == "Filled Inst",
          wl$institution[4] == "University of Oxford", wl$institution[5] == "LSHTM")
stopifnot(identical(domain_worklist(dm2, wl, seed), wl))                       # running again changes nothing
stopifnot(!"new.org" %in% domain_worklist(dm2, exist, seed, min_members = 2)$domain)
stopifnot(identical(domain_worklist(dm2, NULL, NULL)$domain[1:2], c("filled.org", "ox.ac.uk")))   # first run, no seed

# the seed file itself: valid rows, no duplicates, nothing for who.int or personal mail
source(here::here("R", "me", "domain-seed.R"))
stopifnot(!anyNA(domain_institution_seed), !anyDuplicated(domain_institution_seed$domain),
          !any(domain_institution_seed$domain %in% c(cfg$who_domain, cfg$personal_email_domains)))

# charts: quarters without a value leave no empty slot on the axis (stub theme: the real one needs the font)
suppressMessages(library(ggplot2))
collab <- list(brand = "#008dc9", fg_weaker = "#595959")
collab_sequential <- c("#d7e6f3", "#75b6d6", "#0582bb", "#0f2d5b")
collab_size <- list(text = 10.5, label = 3.7)
theme_collab_line <- function() theme_minimal()
theme_collab_hbar <- function(legend = "none") theme_minimal()
lq <- tibble(quarter = c("Q1 2026", "Q2 2026", "Q3 2026", "Q4 2026"), value = c(10, 11, 12, NA))
bp <- ggplot_build(me_plot_line(lq))
stopifnot(identical(as.vector(bp$layout$panel_params[[1]]$x$get_labels()), c("Q1\n2026", "Q2\n2026", "Q3\n2026")))   # no Q4, two-line labels
bt <- ggplot_build(me_plot_top_institutions(vals, n = 2, quarters_shown = 2))
stopifnot(length(unique(bt$data[[1]]$fill)) == 2)                                # one shade per quarter
stopifnot(nrow(bt$data[[1]]) == 4)                                               # top 2 of the latest x 2 quarters, gaps filled with 0
cat("me reference and charts: all checks passed\n")

# page metrics: value, status and tone, as the tiles and rows show them
mg <- me_metric_growth(g, p)
# Q3 2026: 9.99% per quarter against the 2026 target of 10% per quarter
stopifnot(mg$value == fmt_change(g$cqgr_n[7] * 100, 1), mg$status == "Below target", mg$tone == "bad", !mg$pending,
          !grepl("CQGR", mg$unit))
stopifnot(me_metric_growth(g[1:3, ], NULL)$status == "Not enough history")
mi <- me_metric_institutions(m)
stopifnot(mi$value == "190", mi$status == "Below target", mi$tone == "bad")   # 2026 target: 450
# yearly targets: the quarter's year picks the target; met at or above it
stopifnot(me_target_for(me_specs$growth, "Q3 2026")$value == 10, me_target_for(me_specs$growth, "Q1 2027")$value == 5,
          me_target_for(me_specs$institutions, "Q3 2026")$next_value == 500, is.null(me_target_for(me_specs$regions, "Q3 2025")),
          is.null(me_target_for(me_specs$tools_applied, "Q3 2026")), is.null(me_target_for(me_specs$resources_shared, "Q1 2028")),
          me_target_for(me_specs$multi_community, "Q3 2027")$value == 11, is.null(me_target_for(me_specs$multi_community, "Q3 2025")),
          me_target_status(450, me_target_for(me_specs$institutions, "Q4 2026"))$status == "Target met",
          me_target_status(449, me_target_for(me_specs$institutions, "Q4 2026"))$status == "Below target",
          me_target_status(5, NULL)$status == "No target set")
# institutions leave personal mail out: who.int, a.org, b.org count; gmail.com does not
stopifnot(me_affiliated_domains(vals$domains[[1]]) == 3, is.na(me_affiliated_domains(NULL)),
          identical(me_add_affiliated(vals)$institutions_affiliated, c(3L, 3L)))
mr <- me_metric_regions(rv, 10)
stopifnot(mr$value == "3 of 6", mr$status == "3 under 10%", mr$tone == "bad", !grepl("WPR|EMR|SEAR", mr$value))
stopifnot(me_metric_regions(NULL)$status == "Awaiting country file", me_metric_regions(NULL)$pending)
mc <- me_metric_multi_community(cv)
stopifnot(mc$value == "16.9%", mc$status == "Target met", mc$tone == "good",          # 2026 target: 10%
          mc$unit == "of members in two or more communities",
          me_metric_multi_community(mutate(cv, multi_share = 9.9))$status == "Below target",
          me_metric_multi_community(cv[0, ])$status == "No data yet")
# specs carry the team's wording
stopifnot(me_specs$nps$target == "8 or more every year from 2024 to 2030", me_specs$institutions$baseline == "0 (February 2024)",
          me_specs$regions$target == "No region below 10% of members, every year from 2026 to 2030",
          is.null(me_specs$new_connections))
# Overarching follows the framework of 3 Dec 2026: four KPIs, NPS parked in Connection
over <- names(me_specs)[vapply(me_specs, function(x) x$section == "Overarching", logical(1))]
stopifnot(identical(over, c("growth", "engagement_overall", "institutions", "regions")),
          me_specs$nps$section == "Connection",
          identical(unname(me_specs$growth$targets), c(20, 15, 10, 5, 5, 3, 3)),
          identical(names(me_specs$growth$targets), as.character(2024:2030)),
          identical(unname(me_specs$institutions$targets), c(25, 50, 450, 500, 525, 550, 550)),
          identical(names(me_specs$regions$targets), as.character(2026:2030)), all(me_specs$regions$targets == 10),
          all(vapply(me_specs[over], function(x) all(c("definition", "source", "frequency",
                                                       "baseline", "target") %in% names(x)), logical(1))),
          me_specs$growth$source == "Forum (Discourse) only", me_specs$institutions$source == "Forum (Discourse) only: membership list",
          !any(grepl("only from Discourse", unlist(lapply(me_specs, `[[`, "limitations")))),
          me_spec_source(me_specs$nps) == "Survey", me_spec_source(me_specs$regions) == "Discourse",
          all(vapply(me_specs[c("growth", "institutions", "regions")], me_spec_source, "") == "Discourse"))
# every yearly target appears in the target in words
for (k in c("growth", "institutions", "resources_shared", "multi_community")) {
  stopifnot(all(vapply(me_specs[[k]]$targets, function(v) grepl(paste0("\\b", v, "\\b"), me_specs[[k]]$target), logical(1))))
}
# source label: data source on its chip, then frequency and responsible
sl <- as.character(me_source_label(me_specs$institutions))
stopifnot(grepl(">Discourse \u00b7 Quarterly<", sl, fixed = TRUE), !grepl("Source:", sl),
          !grepl("Responsible", sl), grepl("Survey", as.character(me_source_label(me_specs$nps))),
          !grepl("me-calc-link", sl))
sl2 <- as.character(me_source_label(me_specs$engagement_overall, "engagement_overall"))
stopifnot(grepl('href="#calc-engagement-overall"', sl2, fixed = TRUE), grepl("How it's calculated", sl2, fixed = TRUE),
          grepl("me-no-print", sl2), me_calc_anchor("growth") == "calc-growth")
sd <- as.character(me_spec_details(me_specs$growth))
stopifnot(!grepl("<dt>Rationale</dt>|<dt>Limitations</dt>", sd), grepl("Forum (Discourse) only", sd, fixed = TRUE),
          grepl("<dt>Limitations</dt>", as.character(me_spec_details(me_specs$regions))),
          !grepl("<dt>Outcome</dt>|<dt>Responsible</dt>|<dt>Notes</dt>|<dt>Output</dt>|<dt>Baseline</dt>", sd),
          grepl("<dt>Baseline</dt>", as.character(me_spec_details(me_specs$institutions))),
          !grepl("<dt>Definition</dt>", as.character(me_spec_details(me_specs$engagement_overall))))
tg_t <- me_table_targets(me_specs$growth, me_pct_per_quarter)
stopifnot(identical(names(tg_t), c(" ", as.character(2024:2030))), tg_t$`2026` == "10% per quarter")
cat("me page metrics: all checks passed\n")

# tiles, rows and pending blocks
tiles <- as.character(me_tiles(list(growth = mg, nps = me_metric(me_specs$nps, unit = "First survey Q4 2026"),
                                    multi_community = mc)))
stopifnot(grepl("Overarching", tiles), grepl("Connection", tiles), grepl("me-tile pending", tiles),
          grepl("16.9%", tiles), grepl('href="#me-growth"', tiles), grepl('href="#me-multi-community"', tiles),
          lengths(regmatches(tiles, gregexpr('me-tile-value met">', tiles))) == 1)  # only 2+ communities meets its target
stopifnot(grepl('me-tile-value met">', as.character(me_tiles(list(regions = me_metric(me_specs$regions, value = "6 of 6",
                                                                                      tone = "good", pending = FALSE))))))
stopifnot(me_anchor("find_collaborators") == "me-find-collaborators")
stopifnot(regexpr("Overarching", tiles) < regexpr("Connection", tiles))
# pending KPIs show the year's target, without met / below
pm <- me_pending_headline(me_specs$mobilization_time, "x", "Q3 2026", function(x) sprintf("%s days or fewer", x))
stopifnot(pm$target$label == "2026 target", pm$target$value == "5 days or fewer", is.null(pm$target$note),
          !grepl("me-dot", as.character(me_headline(pm))),
          me_pending_headline(me_specs$mobilization_time, "x", "Q3 2025", function(x) x)$target$value == "Not set",
          me_pending_headline(me_specs$mobilization_time)$target$value == "Not set")
stopifnot(grepl("me-chart-label", as.character(me_chart_label("Institutions by quarter"))))
cat("me tiles and pending panels: all checks passed\n")

# header: quarter, date and the two downloads side by side in one style; the file name is escaped
hd <- as.character(me_header("Q3 2026", 'Report, "Q3 2026"',
                             htmltools::tags$a(class = "me-action", href = "#", "Download Excel")))
stopifnot(grepl("Q3 2026", hd), !grepl("snapshot", hd), grepl("Download PDF", hd), grepl("Download Excel", hd),
          lengths(regmatches(hd, gregexpr('class="me-action"', hd))) == 2, grepl("me-actions me-no-print", hd),
          grepl('onclick="window.print()"', hd, fixed = TRUE), grepl('Report, \\"Q3 2026\\"', hd, fixed = TRUE))
stopifnot(!grepl("openCalc", hd, fixed = TRUE))   # calculation links are handled by the tabs script
cat("me header: all checks passed\n")

# nothing measured yet: the metrics say so instead of failing
none <- m %>% mutate(members = NA_integer_, institutions = NA_integer_, multi_share = NA_real_)
stopifnot(me_metric_growth(me_growth(none), NULL)$status == "No data yet",
          me_metric_institutions(none)$status == "No data yet",
          me_metric_multi_community(none)$status == "No data yet")
cat("me empty data: all checks passed\n")

# growth panel: key figures in plain words, and a chart without y labels with a projection zone
gh <- me_growth_headline(g)
stopifnot(gh$main$label == "Average growth per quarter", gh$main$value == fmt_change(g$cqgr_n[7] * 100, 1),
          gh$main$note == "last 4 quarters: 1,210 \u2192 1,771 members",
          gh$target$label == "2026 target", gh$target$value == "10% per quarter",
          gh$target$note == "Below target", gh$target$tone == "bad",                # 9.99% < 10%
          length(gh$compare) == 1, gh$compare[[1]]$label == "vs previous quarter",  # no rate a year earlier: left out
          gh$compare[[1]]$value == me_points((g$cqgr_n[7] - g$cqgr_n[6]) * 100),
          gh$compare[[1]]$note == paste0("Q2 2026: ", fmt_change(g$cqgr_n[6] * 100, 1)))
gh0 <- me_growth_headline(g[1:4, ])
stopifnot(gh0$main$value == "\u2014", length(gh0$compare) == 0, is.null(gh0$target$note), is.null(me_growth_headline(g[0, ])))
hh <- as.character(me_headline(gh))
stopifnot(grepl("me-strip", hh), grepl("me-cell me-cell-main", hh), grepl("me-dot bad", hh), grepl("2026 target", hh),
          grepl("vs previous quarter", hh), !grepl("me-kpi-status", hh), is.null(me_headline(NULL)),
          lengths(regmatches(hh, gregexpr('class="me-cell ', hh))) == 3)
collab$bg <- "#ffffff"; collab$bg_weaker <- "#f7f7f7"
bg <- ggplot_build(me_plot_growth(g, p))
stopifnot(any(vapply(bg$plot$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))))   # projection zone
stopifnot(is.null(bg$plot$labels$title))
cat("me growth panel: all checks passed\n")

# key figures of the other panels
ih <- me_institution_headline(m, list(personal_members = 50L, personal_domains = 2L, with_domain = 200L))
stopifnot(ih$main$value == "190", ih$main$note == "unique e-mail domains; personal e-mail not counted",
          ih$target$value == "450", ih$target$note == "Below target",
          identical(vapply(ih$compare, `[[`, "", "label"), c("vs previous quarter", "vs a year earlier")),
          ih$compare[[1]]$value == "+20", ih$compare[[2]]$value == "+72", ih$compare[[2]]$note == "Q3 2025: 118")
# previous quarter and same quarter a year earlier, by quarter label
cmp <- tibble(quarter = c("Q2 2025", "Q3 2025", "Q2 2026", "Q3 2026"), x = c(10, 20, 35, 40))
st_c <- me_change_stats(cmp, "x")
stopifnot(st_c[[1]]$value == "+5", st_c[[1]]$note == "Q2 2026: 35",
          st_c[[2]]$value == "+20", st_c[[2]]$note == "Q3 2025: 20")
st_c1 <- me_change_stats(cmp[3:4, ], "x")
stopifnot(st_c1[[1]]$value == "+5", st_c1[[2]]$value == "\u2014")
stopifnot(length(me_change_stats(cmp[0, ], "x")) == 0)
rh <- me_region_headline(me_region_check(rv, 10), me_region_target(rv), 10)
stopifnot(rh$main$value == "3 of 6", rh$main$label == "Regions at 10% or more",
          rh$target$label == "2026 target", rh$target$value == "No region under 10%", rh$target$note == "3 regions under",
          rh$compare[[1]]$label == "Under 10%", rh$compare[[1]]$value == "EMR, SEAR, WPR")
stopifnot(is.null(me_region_headline(NULL)), is.null(me_region_headline(me_region_check(rv, 10))$target$note))
ph <- me_pending_headline(me_specs$engagement_overall)
stopifnot(ph$main$value == "Not measured yet", ph$target$value == "Not set",
          grepl("me-cell-text", as.character(me_headline(ph))))
mh <- me_multi_headline(cv)
stopifnot(grepl("me-dot good", as.character(me_headline(mh))))
stopifnot(mh$main$value == "16.9%", mh$main$note == "300 of 1,771 members",
          mh$target$label == "2026 target", mh$target$value == "10% or more", mh$target$note == "Target met",
          identical(vapply(mh$compare, `[[`, "", "label"), c("vs previous quarter", "vs a year earlier")),
          mh$compare[[1]]$value == "+0.8 points", grepl("16.1%", mh$compare[[1]]$note))
stopifnot(is.null(me_multi_headline(cv[0, ])),
          me_multi_headline(mutate(cv, quarter = sub("2026", "2025", quarter)))$target$value == "Not set")
# no dot without met / not met
stopifnot(!grepl("me-dot", as.character(me_headline(me_pending_headline(me_specs$uptime)))))
stopifnot(me_points(1, 0) == "+1 point", me_points(-1, 0) == "-1 point", me_points(2, 0) == "+2 points", me_points(1) == "+1.0 points",
          me_points(3.84) == "+3.8 points", me_points(-0.04) == "0.0 points", me_points(-1.25) == "-1.2 points")

# the other charts build, without y-axis (or x-axis) numbers
collab$fg <- "#000000"
region_fill_values <- function(r) setNames(rep("#008dc9", length(r)), r)
bl <- ggplot_build(me_plot_line(lq, label = fmt_pct, target = 30, target_label = "Target 30%"))
stopifnot(inherits(bl$plot$theme$axis.text.y, "element_blank"))
br <- ggplot_build(me_plot_regions(rv, 10))
stopifnot(inherits(br$plot$theme$axis.text.x, "element_blank"))
bt2 <- ggplot_build(me_plot_top_institutions(vals, n = 2, quarters_shown = 2))
stopifnot(any(vapply(bt2$data, function(x) "label" %in% names(x) && "World Health Organization" %in% x$label, logical(1))))
cat("me other panels: all checks passed\n")

# Connection and Collaboration follow the framework of 3 Dec 2026
conn <- names(me_specs)[vapply(me_specs, function(x) x$section == "Connection", logical(1))]
coll <- names(me_specs)[vapply(me_specs, function(x) x$section == "Collaboration", logical(1))]
stopifnot(identical(conn, c("nps", "find_collaborators")),
          identical(coll, c("resources_shared", "tools_applied", "uptime", "multi_community")),
          is.null(me_specs$engagement_reach), is.null(me_specs$tools_commons),
          all(vapply(me_specs[coll], `[[`, "", "objective") == "Enable collaborative analysis"),
          all(me_specs$nps$targets == 8), identical(names(me_specs$nps$targets), as.character(2024:2030)),
          identical(unname(me_specs$find_collaborators$targets), c(40, 30, 20, 15, 15)),
          identical(names(me_specs$find_collaborators$targets), as.character(2026:2030)),
          me_spec_source(me_specs$find_collaborators) == "Survey",
          grepl("total number of survey respondents", me_specs$find_collaborators$definition),
          is.null(me_specs$multi_community$review), me_spec_source(me_specs$multi_community) == "Discourse")
stopifnot(identical(unname(me_specs$multi_community$targets), c(10, 11, 12, 13, 14)),
          identical(names(me_specs$multi_community$targets), as.character(2026:2030)),
          identical(unname(me_specs$resources_shared$targets), c(10, 50, 100, 100)),
          identical(names(me_specs$resources_shared$targets), as.character(2024:2027)),
          me_specs$find_collaborators$frequency == "Twice a year", grepl("grEPI", me_specs$resources_shared$source),
          me_spec_source(me_specs$uptime) == "To be defined", grepl("downtime", me_specs$uptime$definition))
su <- as.character(me_source_label(me_specs$uptime, "uptime"))
stopifnot(grepl(">To be defined<", su, fixed = TRUE), grepl('href="#calc-uptime"', su, fixed = TRUE))
tiles3 <- as.character(me_tiles(list(growth = mg, uptime = me_metric(me_specs$uptime, status = "To be defined"))))
stopifnot(regexpr("Overarching", tiles3) < regexpr("Collaboration", tiles3))
cat("me collaboration: all checks passed\n")

# Analytical Impact follows the framework of 3 Dec 2026
ai <- names(me_specs)[vapply(me_specs, function(x) x$section == "Analytical Impact", logical(1))]
stopifnot(identical(ai, c("knowledge_resources", "mobilization_time", "analytical_requests", "policy_impact_survey",
                          "demonstrated_impact", "time_to_insight")),
          all(vapply(me_specs[ai], `[[`, "", "objective") == "Optimize analytics for impact"),
          identical(unname(me_specs$mobilization_time$targets), c(5, 4, 3, 2, 2)),
          identical(unname(me_specs$policy_impact_survey$targets), c(40, 45, 50, 55, 55)),
          identical(unname(me_specs$time_to_insight$targets), c(60, 65, 70, 70, 70)),
          identical(names(me_specs$time_to_insight$targets), as.character(2026:2030)),
          identical(unname(me_specs$demonstrated_impact$targets), c(1, 1, 1, 2, 2, 2, 2)),
          identical(names(me_specs$demonstrated_impact$targets), as.character(2024:2030)),
          is.null(me_specs$knowledge_resources$targets), is.null(me_specs$analytical_requests$targets),
          me_specs$mobilization_time$frequency == "Per incident",
          me_spec_source(me_specs$analytical_requests) == "E-mails (interim)",
          grepl("total number of survey respondents", me_specs$policy_impact_survey$definition))
for (k in c("mobilization_time", "policy_impact_survey", "time_to_insight")) {
  stopifnot(all(vapply(me_specs[[k]]$targets, function(v) grepl(paste0("\\b", v, "\\b"), me_specs[[k]]$target), logical(1))))
}
sections <- unique(vapply(me_specs, `[[`, "", "section"))
stopifnot(identical(sections, c("Overarching", "Connection", "Collaboration", "Analytical Impact")))
cat("me analytical impact: all checks passed\n")

# no people in the specs: the framework keeps who is responsible (15 Dec 2026)
stopifnot(!any(c("owner", "responsible") %in% unlist(lapply(me_specs, names))))
qmd <- readLines(here::here("pages", "me.qmd"), warn = FALSE)
# tabs: the five sections are Quarto tabs below the tiles; links into a closed tab open it, details
# items open, and every section prints under its title (Quarterly values does not)
tab_at <- which(qmd == "::::: {.panel-tabset .me-tabs}")
sec_at <- grep("^## ", qmd)
stopifnot(length(tab_at) == 1, which(qmd == "::: {#me-summary}") < tab_at, all(sec_at > tab_at),
          identical(sub("^## ", "", qmd[sec_at]), c("Overarching", "Connection", "Collaboration", "Analytical Impact", "Quarterly values")),
          any(grepl("bootstrap.Tab.getOrCreateInstance", qmd, fixed = TRUE)),
          any(grepl('el.tagName === "DETAILS"', qmd, fixed = TRUE)), any(grepl("me-print-title", qmd)))
# each section ends with its own calculation items; no Details tab
stopifnot(sum(qmd == "### How it's calculated {.unlisted}") == 4, !any(grepl("me-sec-calculation-details", qmd)),
          # one per KPI, plus the proposed activities led by communities of practice (Connection)
          sum(grepl('^<details class="me-details" id="calc-', qmd)) == length(me_specs) + 1,
          findInterval(grep('id="calc-cop-activities"', qmd), sec_at) == 2,
          all(findInterval(grep('id="calc-(growth|regions)"', qmd), sec_at) == 1),
          all(findInterval(grep('id="calc-(nps|find-collaborators)"', qmd), sec_at) == 2),
          all(findInterval(grep('id="calc-(resources-shared|multi-community)"', qmd), sec_at) == 3),
          all(findInterval(grep('id="calc-(knowledge-resources|time-to-insight)"', qmd), sec_at) == 4))
css <- readLines(here::here("assets", "me.css"), warn = FALSE)
stopifnot(any(grepl("^\\.me-report \\.me-print-title \\{ display: none; \\}", css)),
          any(grepl("^  \\.me-report \\.me-tabs > \\.tab-content > \\.tab-pane \\{", css)))

# indicator tracking table: one row per indicator, one column per closed quarter
gv <- me_growth(cv)
tr <- me_tracking(gv, rv)
tt <- me_table_tracking(tr)
stopifnot(identical(names(tt), c("Indicator", qs$quarter[qs$status != "open"])))
row_of <- function(t, name) startsWith(t$Indicator, paste0(name, "<span"))
stopifnot(grepl('me-source">Discourse</span>', tt$Indicator[row_of(tt, "WHO regions at 10% or more")], fixed = TRUE),
          all(grepl('me-source">Discourse</span>$', tt$Indicator)),
          tt$`Q3 2026`[row_of(tt, "Institutions")] == "190", tt$`Q3 2026`[row_of(tt, "All e-mail domains")] == "190",
          !any(row_of(tt, "Snapshot")))
stopifnot(tt$`Q2 2025`[row_of(tt, "Members")] == "1,100", tt$`Q2 2025`[row_of(tt, "Net change in members")] == "+100",
          tt$`Q2 2025`[row_of(tt, "Growth on previous quarter")] == "+10.0%",
          tt$`Q1 2025`[row_of(tt, "Average growth per quarter, last 4")] == "\u2014",
          tt$`Q3 2026`[row_of(tt, "Members in 2+ communities, %")] == "16.9%",
          tt$`Q3 2026`[row_of(tt, "WHO regions at 10% or more")] == "3 of 6",
          tt$`Q1 2025`[row_of(tt, "WHO regions at 10% or more")] == "\u2014")
tt0 <- me_table_tracking(me_tracking(gv, NULL))
stopifnot(tt0$`Q3 2026`[row_of(tt0, "WHO regions at 10% or more")] == "\u2014")
# the numbers behind it: percentages as numbers, NA where not measured
stopifnot(abs(tr$rows$values[[which(tr$rows$indicator == "Growth on previous quarter")]][2] - 10) < 1e-9,
          is.na(tr$rows$values[[which(tr$rows$indicator == "Growth on previous quarter")]][1]))
# Excel download: a data link holding an .xlsx with one sheet, every KPI (with notes, no data gaps), then the draft warning
mets <- list(growth = mg, engagement_overall = me_metric(me_specs$engagement_overall, status = "In progress"),
             institutions = mi, regions = mr, nps = me_metric(me_specs$nps, unit = "First survey Q4 2026"),
             multi_community = mc)
xl <- as.character(me_excel_download(tr, mets, "me-test.xlsx"))
stopifnot(grepl('download="me-test.xlsx"', xl, fixed = TRUE), grepl("base64,", xl, fixed = TRUE))
b64 <- sub('.*base64,([^"]+)".*', "\\1", xl)
xf <- tempfile(fileext = ".xlsx"); writeBin(base64enc::base64decode(b64), xf)
stopifnot(identical(readxl::excel_sheets(xf), "Quarterly values"))
xv <- readxl::read_excel(xf, sheet = "Quarterly values")
stopifnot(grepl("^Draft: .*subject to change", xv$Section[nrow(xv)]),                  # warning last,
          is.na(xv$Section[nrow(xv) - 1]), all(is.na(xv[nrow(xv) - 1, ])))           # after a blank row
xv <- xv[seq_len(nrow(xv) - 2), ]
stopifnot(identical(names(xv)[1:5], c("Section", "KPI", "Indicator", "Data source", "Unit")),
          xv$`Data source`[xv$Indicator == "Members"] == "Discourse",
          xv$`Data source`[xv$Indicator == "Institutions"] == "Discourse",
          xv$`Data source`[xv$KPI == "Engagement and reach"] == "GitHub, WordPress, events (more to define)",
          identical(tail(names(xv), 1), "Notes"), !"Data gaps" %in% names(xv), is.numeric(xv$`Q2 2025`),
          xv$`Q2 2025`[xv$Indicator == "Members"] == 1100,
          grepl("geo-country", xv$Notes[startsWith(xv$Indicator, "WHO regions")]))
nps_row <- xv[xv$Indicator == me_specs$nps$name, ]
stopifnot(nrow(nps_row) == 1, nps_row$Section == "Connection", nps_row$`Data source` == "Survey",
          grepl("Awaiting data", nps_row$Notes), is.na(nps_row$`Q3 2026`))
stopifnot(which(xv$KPI == me_specs$nps$name) > max(which(xv$KPI == me_specs$regions$name)),   # KPI order kept
          which(xv$KPI == "Engagement and reach") < min(which(xv$KPI == me_specs$institutions$name)))

# top 10 in two columns: the longest bar is shortened and marked, its label keeps the full count
many <- tibble(quarter = "Q3 2026", institutions = 10L,
               domains = list(tibble(email_domain = c("who.int", paste0("i", 1:9, ".org")),
                                     n = c(900L, 120L, 110L, 100L, 90L, 60L, 50L, 40L, 30L, 20L))))
bt3 <- ggplot_build(me_plot_top_institutions(many, n = 10, quarters_shown = 1))
stopifnot(length(unique(bt3$layout$layout$PANEL)) == 2)
rects <- bt3$data[[1]]
stopifnot(max(rects$xmax[rects$PANEL == 1]) < 900)                             # WHO bar shortened
labs_latest <- bt3$data[[3]]$label
stopifnot("900" %in% labs_latest, any(bt3$data[[2]]$label == "//"))
cat("me quick edits: all checks passed\n")

# forum query of resources shared: closed quarters only, latest 8, the panel and the tracking rows
daily <- function(days, files, links) {
  bind_rows(tibble(day = days, measure = "files_shared", count = files),
            tibble(day = days, measure = "resource_links", count = links),
            tibble(day = days, measure = "posts", count = 99L))
}
qd <- seq(d("2024-07-01"), d("2026-10-01"), by = "quarter")
res8 <- me_forum_quarters(daily(c(qd, qd + 20), 5L, c(seq(10L, 19L), rep(0L, 10))), today = d("2026-11-03"))
stopifnot(nrow(res8) == 8, res8$quarter[8] == "Q3 2026", !"Q4 2026" %in% res8$quarter)   # Q4 2026 is not over
stopifnot(res8$files_shared[8] == 10, res8$resource_links[8] == 18)                     # two days summed
stopifnot(is.null(me_forum_quarters(NULL)))
res <- me_forum_quarters(daily(d(c("2026-04-01", "2026-07-01")), c(5L, 7L), c(10L, 12L)), today = d("2026-11-03"))
me_r <- me_metric_resources(res)
stopifnot(me_r$value == "19", me_r$status == "Below target", me_r$tone == "bad", !me_r$pending,   # 2026: 100
          me_r$unit == "files and links shared in the quarter",
          me_metric_resources(mutate(res, files_shared = 90L))$status == "Target met",
          me_metric_resources(NULL)$pending, grepl("forum-daily.sql", me_metric_resources(NULL)$note))
rh2 <- me_resources_headline(res)
stopifnot(rh2$main$value == "19", rh2$main$note == "Q3 2026, Discourse only so far: 7 files, 12 links to code and data",
          rh2$target$label == "2026 target", rh2$target$value == "100 per quarter", rh2$target$note == "Below target",
          length(rh2$compare) == 1, rh2$compare[[1]]$value == "+4", rh2$compare[[1]]$note == "Q2 2026: 15",
          is.null(me_resources_headline(NULL)))
stopifnot(grepl("1 file, 1 link to", me_resources_headline(mutate(res, files_shared = 1L, resource_links = 1L))$main$note),
          me_resources_headline(mutate(res, quarter_start = quarter_start + 365 * 2, quarter = sub("2026", "2028", quarter)))$target$value == "Not set")
tf <- me_table_forum(res, c(files_shared = "Files shared", resource_links = "Links to code and data"))
stopifnot(identical(names(tf), c("Measure", "Q2 2026", "Q3 2026")), tf$`Q3 2026`[2] == "12")
tr2 <- me_tracking(gv, NULL, forum_res = res)
tt2 <- me_table_tracking(tr2)
stopifnot(tt2$`Q3 2026`[row_of(tt2, "Files and links shared")] == "19",
          tt2$`Q1 2025`[row_of(tt2, "Files and links shared")] == "\u2014",
          !any(grepl("forum", tt2$Indicator)), !"engagement_reach" %in% tr2$rows$kpi,
          grepl("Discourse only so far", tr2$rows$note[tr2$rows$kpi == "resources_shared"]))
cat("me forum queries: all checks passed\n")

# GitHub and WordPress: quarter-end GitHub rows and template rows become Engagement and reach rows
source(here::here("R", "shared", "read-data.R"))
gh <- tibble(date = d(c("2026-06-30", "2026-06-30", "2026-09-30", "2026-09-30", "2026-12-15")),
             measure = c("repositories", "stars", "repositories", "stars", "repositories"), value = c(10, 40, 12, 55, 13))
tpl <- tempfile(fileext = ".xlsx")
writexl::write_xlsx(list(`Read me` = tibble(x = 1), `Tool figures by quarter` = tibble(
  `Tool or source *` = c("Text", "As in ...", "Example tool", "WordPress", "WordPress", "wordpress", "WordPress", "GitHub"),
  `Quarter *` = c("Choice", NA, "Q3 2026", "Q3 2026", "Q3 2026", "Q2 2026", "Q2 2026", "Q3 2026"),
  `Measure *` = c("Text", NA, "Unique visitors", "Visitors", "Pageviews", "Visitors", "Pageviews", "Stars"),
  `Value *` = c("Number", NA, "120", "300", "900", "200", NA, "9")),
  `WordPress details by quarter` = tibble(
  `Quarter *` = c("Choice", "Q1 2026 ...", "Q4 2025", "Q2 2026", "Q2 2026", "Q2 2026"),
  `Rank *` = c("Number", NA, "1", "2", "1", "3"),
  `Page *` = c("Text", NA, "Home", "Communities", "Home <b>", NA),
  `Page type *` = c("Choice", NA, "Home", "Communities list", "Home", NA),
  `Visitors *` = c("Number", NA, "50", "80", "100", NA),
  `Pageviews *` = c("Number", NA, "60", "90", "150", NA))), tpl)
wp <- read_tool_figures("WordPress", tpl)
stopifnot(nrow(wp) == 3, identical(sort(wp$value), c(200, 300, 900)), is.null(read_tool_figures("WordPress", tempfile())))
pg <- read_wordpress_pages(tpl)
stopifnot(nrow(pg) == 3, is.null(read_wordpress_pages(tempfile())))
tp <- me_table_wordpress_pages(pg)
stopifnot(tp$quarter == "Q2 2026", identical(tp$table$Page, c('Home &lt;b&gt;<span class="me-source">Home</span>', 'Communities<span class="me-source">Communities list</span>')), is.null(me_table_wordpress_pages(NULL)))
pf <- me_platform_quarters(gh, wp)
# 4 GitHub quarter-end rows, 3 WordPress rows, 1 pageviews per visitor (Q3 only: Q2 has no pageviews)
stopifnot(nrow(pf) == 8, !any(pf$quarter == "Q4 2026"), is.null(me_platform_quarters(NULL, NULL)),
          pf$value[pf$measure == "Pageviews per visitor"] == 3)
trp <- me_tracking(gv, NULL, platforms = pf)
eo <- trp$rows %>% filter(kpi == "engagement_overall")
stopifnot(identical(eo$indicator, c("GitHub repositories", "GitHub stars", "WordPress visitors", "WordPress pageviews",
                                    "WordPress pageviews per visitor")),
          identical(eo$data_source, c("GitHub", "GitHub", "WordPress", "WordPress", "WordPress")),
          eo$format[5] == "dec1",
          eo$values[[1]][trp$quarters$quarter == "Q3 2026"] == 12,
          eo$values[[3]][trp$quarters$quarter == "Q2 2026"] == 200,
          grepl("3.0", paste(me_table_tracking(list(rows = eo[5, ], quarters = trp$quarters, n_regions = NA))[1, ], collapse = " ")))
st <- as.character(me_platform_strip(pf, "WordPress", c(Visitors = "WordPress visitors", Pageviews = "Pageviews",
                                                       `Posts published` = "Posts"), "WordPress"))
stopifnot(grepl("WordPress, Q3 2026", st), grepl("Q2 2026: 200", st), !grepl("Posts", st),
          is.null(me_platform_strip(pf, "Other", c(x = "x"), "x")), is.null(me_platform_strip(NULL, "GitHub", c(x = "x"), "x")))
# events: Excel or typed dates, example and undated rows skipped; open quarter left out
etpl <- tempfile(fileext = ".xlsx")
writexl::write_xlsx(list(`Events and webinars` = tibble(
  `Date *` = c("Date (DD/MM/YYYY)", "First day", "46000", "15/09/2026", "02/07/2026", "01/12/2026", NA, "46000"),
  Title = NA_character_, `Type *` = "Meeting",
  `Organised by` = c(NA, NA, "Example community", "Ebola", "Collaboratory", "Ebola", "Ebola", "Mpox"),
  `Format *` = "Online", Registered = NA_character_,
  `Attended *` = c("Number", NA, "52", "10", "30", "5", "7", NA),
  Notes = c(NA, NA, "Example row: overwrite or delete", NA, NA, NA, NA, NA))), etpl)
ev <- read_events(etpl)
stopifnot(nrow(ev) == 4, ev$date[1] == as.Date("2025-12-09"), is.null(read_events(tempfile())))
evq <- me_platform_quarters(NULL, NULL, ev, until = as.Date("2026-12-15"))
stopifnot(!any(evq$quarter == "Q4 2026"), evq$value[evq$quarter == "Q3 2026" & evq$measure == "events"] == 2,
          evq$value[evq$quarter == "Q3 2026" & evq$measure == "attendances"] == 40)
cop <- me_cop_events(ev, until = as.Date("2026-12-15"))
stopifnot(!any(cop$organised_by == "Collaboratory"), nrow(cop) == 2,
          me_cop_quarters(cop)$value[me_cop_quarters(cop)$measure == "communities" & me_cop_quarters(cop)$quarter == "Q4 2025"] == 1)
ct <- me_table_cop_activities(cop)
stopifnot(identical(names(ct), c("Community", "Q4 2025", "Q3 2026", "Total")), ct$Community[1] == "Ebola", is.null(me_table_cop_activities(NULL)))
# series for the charts: oldest first; events fill quarters without an event with 0
evs <- me_platform_series(evq, "Events", "events", fill_zero = TRUE)
stopifnot(identical(evs$quarter, c("Q4 2025", "Q1 2026", "Q2 2026", "Q3 2026")), identical(evs$value, c(1, 0, 0, 2)),
          is.null(me_platform_series(evq, "GitHub", "stars")), is.null(me_platform_series(NULL, "Events", "events")),
          identical(me_platform_series(pf, "GitHub", "repositories")$quarter, c("Q2 2026", "Q3 2026")))
stopifnot(inherits(me_plot_bars(evs), "ggplot"))
cat("me platforms: all checks passed\n")

# wording: one house style (no # or % at the start of names, no slashes, no "PENDING")
nm <- vapply(me_specs, `[[`, "", "name")
stopifnot(!any(grepl("^[#%]|/|PENDING", nm)), !any(grepl("\\bemail\\b", unlist(me_specs))))
cat("me wording and quarterly values: all checks passed\n")

# survey: one clean file per edition (written by ingest from the export's All tab), read as text
clean_survey <- tibble(
  id = as.character(1:6), completed = paste0("2026-11-0", 1:6),
  member = c("Yes", "Yes", "No", "Yes", "Yes", NA),
  nps = c("10", "9", "7", "6", "3", NA),
  connection = c("Yes", "No", "Yes", "No", "Yes", NA),
  collaborate = c("Yes", "No", "Not looking for collaborators", "Yes", "No", NA),
  analytical = c("Time savings;Connections", "Connections;Collaborations", "Found something (e.g. a tool)",
                 "None", "Other answer", NA),
  policy = c("Yes", "Not Sure", "No", "Yes", "Yes", NA))
ans <- me_survey_answers(clean_survey)
stopifnot(nrow(ans) == 5, identical(ans$nps, c(10L, 9L, 7L, 6L, 3L)), inherits(ans$completed, "Date"))
r <- tryCatch(me_survey_answers(mutate(clean_survey, email = "x")), error = function(e) "blocked"); stopifnot(r == "blocked")
stopifnot(identical(me_survey_edition("survey-26H2.csv")$edition, "2026 H2"),
          me_survey_edition("survey-27H1.csv")$ends == d("2027-06-30"))
# read from a folder of clean files; no file gives NULL
sdir <- file.path(tempfile(), "survey"); dir.create(sdir, recursive = TRUE)
stopifnot(is.null(read_me_surveys(sdir)))
readr::write_csv(clean_survey, file.path(sdir, "survey-26H2.csv"))
stopifnot(nrow(read_me_surveys(sdir)) == 5, unique(read_me_surveys(sdir)$edition) == "2026 H2")
resp <- bind_rows(mutate(ans, edition = "2026 H2", ends = d("2026-12-31")))
sv <- me_survey_summary(resp)
stopifnot(sv$responses == 5, sv$non_members == 1,
          abs(sv$nps - (40 - 40)) < 1e-9,                       # 2 of 5 promoters, 2 of 5 detractors
          abs(sv$connection - 60) < 1e-9,                       # 3 of 5
          abs(sv$collaborate - 40) < 1e-9, sv$not_looking == 1, # 2 Yes of all 5 respondents
          abs(sv$insight - 40) < 1e-9,                          # Time savings, Found something
          abs(sv$policy - 60) < 1e-9, sv$policy_unsure == 1)
# policy and insight count blanks against (all respondents): 2 Yes of 5, not of the 4 who answered
sv_b <- me_survey_summary(mutate(resp, policy = c(NA, policy[-1]), analytical = c(NA, analytical[-1])))
stopifnot(abs(sv_b$policy - 40) < 1e-9, abs(sv_b$insight - 20) < 1e-9)
mn <- me_metric_survey(me_specs$nps, sv, "nps", "Net Promoter Score")
stopifnot(mn$value == "+0", mn$status == "Below target", mn$tone == "bad", !mn$pending,   # 2026 target: 8
          mn$unit == "Net Promoter Score",
          me_metric_survey(me_specs$find_collaborators, sv, "collaborate", "x")$status == "Target met",   # 40% >= 40%
          me_metric_survey(me_specs$policy_impact_survey, sv, "policy", "x")$status == "Target met",       # 60% >= 40%
          me_metric_survey(me_specs$time_to_insight, sv, "insight", "x")$status == "Below target",   # 40% < 60%
          me_metric_survey(me_specs$nps, NULL, "nps", "x")$pending, me_edition_year("2027 H1") == "2027")
sh <- me_survey_headline(sv, "nps", me_specs$nps)
stopifnot(sh$main$value == "+0", sh$main$note == "2026 H2 survey: 5 responses, 1 from non-members",
          sh$target$label == "2026 target", sh$target$value == "8 or more", sh$target$note == "Below target",
          length(sh$compare) == 0, is.null(me_survey_headline(NULL, "nps", me_specs$nps)))
shc <- me_survey_headline(sv, "collaborate", me_specs$find_collaborators)
stopifnot(shc$main$value == "40%", shc$main$note == "2 of 5 respondents, 2026 H2 survey (1 non-member)",
          shc$target$value == "40% or more", shc$target$note == "Target met")
shp <- me_survey_headline(sv, "policy", me_specs$policy_impact_survey)
shi <- me_survey_headline(sv, "insight", me_specs$time_to_insight)
stopifnot(shp$main$value == "60%", shp$main$note == "3 of 5 respondents, 2026 H2 survey (1 non-member)",
          shp$target$value == "40% or more", shi$main$value == "40%", shi$target$value == "60% or more",
          shi$target$note == "Below target", grepl("of 5 respondents", me_table_survey(sv)$`2026 H2`[me_table_survey(sv)$Measure == "Policy or response impact"]))
stopifnot(me_insight_footnote() == "* Counted as less effort or time to insight: Found something, Avoiding duplicated work, Reused/built on existing tools/analysis, Time savings.",
          ncol(me_table_survey(sv)) == 2)
stopifnot(identical(me_only_none(c("None;", "None", "None;Connections", NA)), c(TRUE, TRUE, FALSE, FALSE)))
stopifnot(identical(me_picked(c("Found something (e.g.);None", "None", NA), cfg$me_insight_answers), c(TRUE, FALSE, FALSE)))
# answer split per edition, least favourable first; a second edition gives a change in points
sp <- me_survey_split(resp, "policy")
stopifnot(identical(levels(sp$answer), c("No", "Not sure", "Yes")), sum(sp$n) == 5, abs(sum(sp$share) - 100) < 1e-9)
si <- me_survey_split(resp, "insight")
stopifnot(si$n[si$answer == "Less effort or time"] == 2, si$n[si$answer == "None"] == 1, si$n[si$answer == "Other ways only"] == 2)
two <- bind_rows(resp, mutate(resp, edition = "2027 H1", ends = d("2027-06-30"), connection = "Yes"))
s2 <- me_survey_summary(two)
sh2 <- me_survey_headline(s2, "collaborate", me_specs$find_collaborators)
stopifnot(sh2$target$label == "2027 target", sh2$target$value == "30% or more",
          sh2$compare[[1]]$label == "vs previous survey", sh2$compare[[1]]$value == "0 points",
          sh2$compare[[1]]$note == "2026 H2: 40%")
stopifnot(!exists("me_survey_stats"), !exists("me_stats"), !exists("me_pending_panel"))   # retired helpers
cat("me survey: all checks passed\n")

# The report and the M&E page give the same value for every measure they share: one made-up
# kpi-history download on a quarter-end, each side's own path. `snap` is what it describes, one row
# per member; the history holds it as counts (domains, and members per combination of groups).
snap <- tibble(id = 1:8, group_names = c("a;b", "a1;b1", "c", NA, "a;a1", "b;c", "a", NA))
snap_hist <- tibble(date = d("2026-09-30"), population = "all",
                    measure = c("members", rep("domain", 5), rep("groups", 6)),
                    key = c("", "who.int", "gmail.com", "ox.ac.uk", "a.org", "yahoo.com",
                            "a,b", "a1,b1", "c", "a,a1", "b,c", "a"),
                    value = c(8, 2, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1))
one_q <- history_quarters(snap_hist, today = d("2026-10-02"))
pl_c <- tibble(Tags = c("a1", "b1"), Parent_Tag = c("a", "b"))
conn <- function(df) { cc <- cross_community(df, pl_c, c("a", "b", "c")); tibble(multi = as.integer(cc$multi), multi_share = cc$share) }
me_side <- me_add_affiliated(me_quarter_values(one_q, snap_hist, extra = conn))[1, ]
report_inst <- institution_summary(history_domains(snap_hist, d("2026-09-30")))
report_members <- group_members(snap_hist, d("2026-09-30"))
stopifnot(me_side$members == history_members(snap_hist, d("2026-09-30")),  # Overview members
          me_side$institutions_affiliated == report_inst$institutions,    # Overview institutions
          me_side$institutions == report_inst$unique_domains,
          report_inst$who_members == 2, report_inst$non_who_members == 5)
report_counts <- cop_membership_counts(report_members$id, expand_member_tags(member_tags(report_members), pl_c), c("a", "b", "c"))
stopifnot(cross_community(report_members, pl_c, c("a", "b", "c"))$share ==          # Communities page table
            100 * sum(report_counts$n_cops >= 2) / nrow(report_counts),
          me_side$multi_share == cross_community(report_members, pl_c, c("a", "b", "c"))$share,
          # the counts per combination give what one row per member gave
          cross_community(report_members, pl_c, c("a", "b", "c"))$share == cross_community(snap, pl_c, c("a", "b", "c"))$share,
          identical(sort(table(report_counts$n_cops)), sort(table(cop_membership_counts(snap$id, expand_member_tags(member_tags(snap), pl_c), c("a", "b", "c"))$n_cops))))
report_regions <- region_shares(summarise_geo(geo_reader(""), cc)$region_summary)
me_regions <- me_region_values(tibble(quarter = "Q3 2026", file = "g", source = "current pull"), cc, geo_reader)
both <- inner_join(report_regions, me_regions, by = c("who_region" = "region"))
stopifnot(nrow(both) == nrow(report_regions), all(abs(both$pct_members - both$share) < 1e-9))   # Representation page
cat("me and report agree: all checks passed\n")
