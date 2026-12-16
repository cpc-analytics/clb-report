# M&E survey: reads the clean survey files (data/clean/survey/me-survey-<YY>H<N>.csv, written by
# scripts/ingest-data.R) and calculates each survey KPI per edition.

# One clean file per survey edition, data/clean/survey/me-survey-<YY>H<N>.csv, written by
# scripts/ingest-data.R from the export's "All" tab. It holds only the answer columns of
# cfg$me_survey_questions (id, completed, member, nps, connection, collaborate, analytical, policy).

# Edition of a file name: "me-survey-26H2.csv" -> label "2026 H2", ends 31 Dec 2026
me_survey_edition <- function(file, pattern = cfg$me_survey_file) {
  m <- regmatches(file, regexec(pattern, file))[[1]]
  year <- 2000L + as.integer(m[2]); half <- as.integer(m[3])
  list(edition = sprintf("%d H%d", year, half), file = file,
       ends = as.Date(sprintf("%d-%s", year, if (half == 1) "06-30" else "12-31")))
}

# One edition's answers, typed. Rows without an Id or without any answer are dropped.
# `df` has the clean file's columns (all read as text).
me_survey_answers <- function(df) {
  stop_if_unexpected(df, names(cfg$me_survey_questions), "M&E survey file")
  text <- setdiff(names(cfg$me_survey_questions), c("id", "completed", "nps"))
  df %>%
    mutate(id = suppressWarnings(as.integer(id)),
           nps = suppressWarnings(as.integer(nps)),
           completed = suppressWarnings(as.Date(completed)),
           across(all_of(text), ~ na_if(trimws(as.character(.x)), ""))) %>%
    filter(!is.na(id), !(is.na(nps) & is.na(member) & is.na(connection) & is.na(collaborate) &
                           is.na(analytical) & is.na(policy)))
}

# Every edition, one row per response with its edition. NULL without a clean survey file.
read_me_surveys <- function(dir = file.path(cfg$dir_clean, "survey")) {
  files <- list.files(dir, pattern = cfg$me_survey_file)
  files <- files[grepl("\\.csv$", files)]
  if (length(files) == 0) return(NULL)
  bind_rows(lapply(files, function(f) {
    ed <- me_survey_edition(f)
    df <- readr::read_csv(file.path(dir, f), col_types = readr::cols(.default = "c"), show_col_types = FALSE)
    me_survey_answers(df) %>% mutate(edition = ed$edition, ends = ed$ends, .before = 1)
  })) %>% arrange(ends)
}

# Share (percent) of `hit` among answered rows
me_share <- function(hit, answered) if (sum(answered) == 0) NA_real_ else sum(hit & answered) / sum(answered) * 100

# Did a multiple-choice answer ("a;b;c") include one of `options` (matched on their start)?
me_picked <- function(answer, options) {
  vapply(strsplit(ifelse(is.na(answer), "", answer), ";"), function(parts) {
    parts <- tolower(trimws(parts))
    any(vapply(tolower(options), function(o) any(startsWith(parts, o)), logical(1)))
  }, logical(1))
}

# One row per edition: responses, non-members, and each metric with the counts behind it.
#   NPS          % scoring 9-10 minus % scoring 0-6 (from -100 to +100)
#   connection   Yes / everyone who answered
#   collaborate  Yes / all respondents of the edition (framework of 3 Dec 2026): No, "Not looking for
#                collaborators" and blanks count against; "not looking" is still counted apart
#   insight      picked at least one of cfg$me_insight_answers / all respondents (framework of 3 Dec 2026)
#   policy       Yes / all respondents (framework of 3 Dec 2026): No, Not sure and blanks count against
# Everyone counts, members or not.
me_survey_summary <- function(responses, insight = cfg$me_insight_answers) {
  if (is.null(responses) || nrow(responses) == 0) return(NULL)
  is <- function(x, value) !is.na(x) & tolower(x) == tolower(value)
  responses %>%
    group_by(edition, ends) %>%
    summarise(
      responses   = n(),
      non_members = sum(is(member, "No")),
      nps_n       = sum(!is.na(nps)),
      promoters   = me_share(!is.na(nps) & nps >= 9, !is.na(nps)),
      detractors  = me_share(!is.na(nps) & nps <= 6, !is.na(nps)),
      connection_n   = sum(!is.na(connection)),
      connection_yes = sum(is(connection, "Yes")),
      collaborate_yes = sum(is(collaborate, "Yes")),
      collaborate_no  = sum(is(collaborate, "No")),
      not_looking     = sum(!is.na(collaborate) & startsWith(tolower(collaborate), "not looking")),
      insight_n   = sum(!is.na(analytical)),
      insight_yes = sum(me_picked(analytical, insight)),
      policy_n    = sum(!is.na(policy)),
      policy_yes  = sum(is(policy, "Yes")),
      policy_unsure = sum(is(policy, "Not sure")),
      .groups = "drop") %>%
    mutate(nps = promoters - detractors,
           connection  = ifelse(connection_n > 0, connection_yes / connection_n * 100, NA_real_),
           collaborate = ifelse(responses > 0, collaborate_yes / responses * 100, NA_real_),
           insight = ifelse(responses > 0, insight_yes / responses * 100, NA_real_),
           policy  = ifelse(responses > 0, policy_yes / responses * 100, NA_real_)) %>%
    arrange(ends)
}

# Year of a survey edition: "2026 H2" -> "2026" (it picks the edition's yearly target)
me_edition_year <- function(edition) sub(" H[12]$", "", edition)

# Was "None" the only answer picked ("None" or "None;")?
me_only_none <- function(answer) {
  vapply(strsplit(ifelse(is.na(answer), "", answer), ";"), function(parts) {
    parts <- tolower(trimws(parts)); parts <- parts[parts != ""]
    length(parts) > 0 && all(parts == "none")
  }, logical(1))
}

# How answers split, per edition: one row per edition and answer, ordered from the least to the
# most favourable answer. Multiple-choice "improved your analytical work" is grouped into
# less effort or time / other ways only / none.
me_survey_split <- function(responses, key, insight = cfg$me_insight_answers) {
  r <- responses
  lv <- switch(key,
    nps = c("Detractors (0\u20136)", "Passives (7\u20138)", "Promoters (9\u201310)"),
    connection = c("No", "Yes"),
    collaborate = c("No", "Not looking", "Yes"),
    insight = c("None", "Other ways only", "Less effort or time"),
    policy = c("No", "Not sure", "Yes"))
  answer <- switch(key,
    nps = ifelse(is.na(r$nps), NA, ifelse(r$nps <= 6, lv[1], ifelse(r$nps <= 8, lv[2], lv[3]))),
    collaborate = ifelse(is.na(r$collaborate), NA,
                         ifelse(startsWith(tolower(r$collaborate), "not looking"), "Not looking", r$collaborate)),
    insight = ifelse(is.na(r$analytical), NA,
                     ifelse(me_picked(r$analytical, insight), lv[3],
                            ifelse(me_only_none(r$analytical), lv[1], lv[2]))),
    r[[key]])
  # answers matched case-insensitively to the levels (the form says "Not Sure")
  answer <- lv[match(tolower(answer), tolower(lv))]
  tibble(edition = r$edition, ends = r$ends, answer = answer) %>%
    filter(!is.na(answer)) %>%
    count(edition, ends, answer) %>%
    group_by(edition) %>% mutate(share = n / sum(n) * 100) %>% ungroup() %>%
    mutate(answer = factor(answer, levels = lv)) %>%
    arrange(ends)
}
