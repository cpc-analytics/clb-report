# Central settings for the report. Every threshold, window and path used by more
# than one script lives here so that definitions cannot drift between pages.

cfg <- list(
  # Folders. Every new file goes into data/raw/; ingest-data.R sorts it into data/clean/ and
  # data/forum-stats/, which everything else reads.
  # Set CLB_RAW_DIR to keep raw exports outside the repository folder.
  dir_raw    = Sys.getenv("CLB_RAW_DIR", unset = here::here("data", "raw")),
  dir_clean  = here::here("data", "clean"),
  dir_reference   = here::here("data", "reference"),    # community tags, country codes, M&E template
  dir_forum_stats = here::here("data", "forum-stats"),  # daily forum totals

  # Group tag that marks Secretariat staff (used for the "without Secretariat" view)
  secretariat_group = "CollabSecretariat",
  who_domain        = "who.int",

  # Forum category of each CoP (Category_Id in the forum). Topics, posts and likes of a CoP
  # are those of its category and every subcategory below it. A CoP missing here shows n/a.
  cop_categories = c(
    "AI_Analytics" = 83, "AI_DM_2025_convening" = 75, "AIDERS" = 93,
    "community_leaders" = 60, "Data_Harmonization" = 42, "DengueAnalytics" = 33,
    "DTD_data-to-decision" = 19, "ebola_community" = 105, "EIOS_Community" = 21,
    "Epi-Parameters" = 6, "epipipelines" = 7, "Epiverse_Community" = 63,
    "EWARS" = 89, "InfluenzaEpiAA" = 49, "IPSN_COP_Data" = 18, "IPSN_COP_WES" = 66,
    "IPSN_ECHO" = 103, "MODHA" = 90, "mpox" = 8, "PHI_SEARO" = 82,
    "PS_Community" = 71, "RSV_Surveillance" = 54
  ),

  # Forum queries (queries/*.sql), downloaded into data/raw/ and moved by ingest to
  # data/forum-stats/<name>-YYYY-MM-DD.csv; the newest file of each is used
  forum_queries = c(
    daily       = "forum-daily",   # signups, topics, posts, likes, files and links per day
    communities = "communities",   # categories with parents and all-time activity
    history     = "kpi-history"    # KPIs on past dates
  ),

  # First year of the quarter-ends in kpi-history (and the GitHub counts)
  history_first_year = 2024,
  github_first_year = 2025,

  # Activity windows, in days before the date measured. queries/kpi-history.sql has the same
  # values written in (tests/test-metrics.R checks).
  active_days  = 90,    # Active: visited 0 to 89 days before
  dormant_days = 180,   # Dormant: last visit 90 to 179 days before; Uninterested: 180 or more
  posting_days = 30,    # "In the month": posting, reading time and the monthly averages

  # Long-term retention: of the accounts at least retention_window_days old, the share with no
  # gap above retention_gap_days between visits over the last retention_window_days
  retention_gap_days    = 90,
  retention_window_days = 365,

  # Engagement: reading minutes per month (posting_days), averaged over the last engagement_days
  engagement_days     = 90,
  engagement_high     = 15,
  engagement_moderate = 2,

  # KPI targets (share of members)
  target_active    = 0.30,
  target_retention = 0.30,

  # Random seed for the community network layout, so the map does not change between renders
  layout_seed = 1,

  # Length of the trend charts, in days
  trend_window_days = 84,

  # M&E membership growth: compound quarterly growth rate (CQGR) over the latest
  # me_cqgr_quarters quarters, projected me_projection_quarters quarters ahead
  me_cqgr_quarters       = 4,
  me_projection_quarters = 4,


  # M&E institutions: e-mail domains of personal mail providers. They carry no link to an
  # institution, so they are grouped under one label and left out of the top institutions.
  # Named institutions beyond who.int go in data/reference/domain-institutions.csv (domain, institution).
  personal_email_domains = c(
    "gmail.com", "googlemail.com", "yahoo.com", "yahoo.fr", "yahoo.co.uk", "ymail.com",
    "hotmail.com", "hotmail.fr", "hotmail.co.uk", "outlook.com", "live.com", "msn.com",
    "icloud.com", "me.com", "aol.com", "proton.me", "protonmail.com", "gmx.com", "gmx.de",
    "mail.com", "zoho.com", "yandex.com", "yandex.ru", "qq.com", "163.com", "126.com"
  ),
  personal_email_label = "Personal e-mail",
  who_institution_label = "World Health Organization",
  me_top_institutions  = 10,

  # M&E regional distribution: no WHO region should hold less than this share (percent)
  # of the members who have a region
  me_region_min_share = 10,

  # M&E hand-collected data (manual data template). Figures of tools without a query or script
  # (WordPress) are read from its "Tool figures by quarter" sheet.
  me_manual_workbook   = here::here("data", "reference", "me-data-template.xlsx"),
  me_manual_sheet      = "Tool figures by quarter",
  me_pages_sheet       = "WordPress details by quarter",
  me_events_sheet      = "Events and webinars",

  # GitHub: scripts/github-stats.R counts the organisation's public repositories (counts only) into
  # data/forum-stats/github-YYYY-MM-DD.csv. Repositories that are no community resource are left out.
  github_org     = "WHO-Collaboratory",
  github_file    = "github",
  github_exclude = c(".github", "documentation", "b2c-custom-pages", "collaboratory-grepi-web",
                     "invite-collaborator-action"),
  # M&E survey: one export per edition, saved as data/raw/me-survey-<YY>H<N>.xlsx (26H2 =
  # second half of 2026). Ingest reads the tab below and keeps only the answer columns, found by the
  # start of the question; e-mail, name, contact and free text never leave the raw file. The clean
  # file is data/clean/me-survey-<YY>H<N>.csv.
  me_survey_file       = "^me-survey-(\\d{2})H([12])\\.(xlsx|csv)$",
  me_survey_tab        = "All",
  me_survey_questions  = c(
    id          = "Id",
    completed   = "Completion time",
    member      = "Are you a member of Collaboratory",
    nps         = "How likely are you to recommend",
    connection  = "Have you made at least one new connection",
    collaborate = "Have you been able to find people",
    analytical  = "Has engagement with Collaboratory improved",
    policy      = "Does participation in Collaboratory influence"
  ),
  # "Has engagement with Collaboratory improved your analytical work…": answers that count as
  # less effort or time to insight (Connections and Collaborations are measured elsewhere)
  me_insight_answers   = c("Found something", "Avoiding duplicated work",
                           "Reused/built on existing tools/analysis", "Time savings"),

  # Institutions are shown as "N+", rounded down to a multiple of this
  institutions_round_down_to = 50,

  # Community Pulse Survey rounds. Column numbers refer to the raw export
  # (header in row 1). Only these columns are kept at ingest; free-text and
  # identifying columns are dropped. language = NA means the export has no
  # language column, languages_note is then used as is.
  survey_rounds = list(
    list(id = "2025-06", label = "June 2025",
         raw = "pulse-survey-2025-06.csv",
         columns = c(Satisfaction = 8, Recommended = 9, Network = 10, Analysis = 11,
                     Events = 12, Access = 13, Knowledge = 14, Interaction = 15),
         language = NA_integer_,
         languages_note = "English (41), French (5), and Spanish (3)"),
    list(id = "2025-12", label = "December 2025",
         raw = "pulse-survey-2025-12.csv",
         columns = c(Satisfaction = 7, Recommended = 8, Network = 9, Analysis = 10,
                     Events = 11, Access = 12, Knowledge = 13, Interaction = 14),
         language = 6L,
         languages_note = NA_character_)
  )
)

# Display labels built from the thresholds above, so text and tables never
# disagree with the calculation.
activity_levels <- c("Active", "Dormant", "Uninterested")
activity_labels <- c(
  Active       = sprintf("Active (seen in last %d days)", cfg$active_days),
  Dormant      = sprintf("Dormant (%d-%d days ago)", cfg$active_days, cfg$dormant_days - 1),
  Uninterested = sprintf("Uninterested (%d days or more)", cfg$dormant_days)
)

engagement_levels <- c("High", "Moderate", "Barely")
engagement_labels <- c(
  High     = sprintf("Highly engaged (%d+ min/month)", cfg$engagement_high),
  Moderate = sprintf("Moderately engaged (%d-%d min/month)", cfg$engagement_moderate, cfg$engagement_high),
  Barely   = sprintf("Barely engaged (under %d min/month)", cfg$engagement_moderate)
)
