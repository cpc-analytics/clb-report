# Community Pulse Survey results. Requires config.R (rounds) and metrics.R.
# Reads the minimised survey files from data/clean/survey/ (answer columns only,
# see ingest-data.R). Defines survey_results, a list with one entry per round.

library(readr)
library(dplyr)
library(tidyr)

# Yes, Somewhat, No, I didn't know about this
custom_palette <- c(collab$brand_stronger, collab$brand, collab$cat1, collab$fg_weakest)

satisfaction_levels <- c("Very dissatisfied", "Somewhat dissatisfied",
                         "Neutral", "Somewhat satisfied", "Very satisfied")

question_labels <- c(
  "Network"      = "Networking, connecting with others",
  "Analysis"     = "Opportunities to Collaborate and/or conduct joint analysis",
  "Events"       = "Attending events (webinars, meetings, workshops etc)",
  "Access"       = "Access to tools, code, packages, and/or data",
  "Knowledge"    = "Knowledge sharing",
  "Interaction"  = "Interaction with decision makers"
)

# ---- Helper functions ------------------------------------------------------

# Promoter / passive / detractor shares. Neutral answers count as detractors.
compute_nps <- function(data, rec_col = "Recommended") {
  data %>%
    mutate(
      nps_group = case_when(
        .data[[rec_col]] == "Very likely"     ~ "Promoter",
        .data[[rec_col]] == "Somewhat likely" ~ "Passive",
        .data[[rec_col]] %in% c("Neutral", "Somewhat unlikely", "Very unlikely",
                                "Somewhat Unlikely") ~ "Detractor",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(nps_group)) %>%
    count(nps_group) %>%
    mutate(pct = n / sum(n) * 100)
}

nps_share <- function(nps_summary, group) {
  v <- nps_summary$pct[nps_summary$nps_group == group]
  if (length(v) == 0) 0 else v
}

compute_satisfaction <- function(data, sat_col = "Satisfaction") {
  data %>%
    filter(!is.na(.data[[sat_col]])) %>%
    count(Satisfaction = .data[[sat_col]]) %>%
    mutate(
      pct = n / sum(n) * 100,
      Satisfaction = factor(Satisfaction, levels = satisfaction_levels)
    )
}

compute_value_summary <- function(data, cols = names(question_labels)) {
  data %>%
    select(all_of(cols)) %>%
    pivot_longer(cols = everything(), names_to = "Question", values_to = "Response") %>%
    filter(!is.na(Response)) %>%
    group_by(Question, Response) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(Question) %>%
    mutate(pct = n / sum(n) * 100) %>%
    ungroup() %>%
    mutate(
      pct_signed = case_when(
        Response %in% c("Yes", "Somewhat") ~ pct,
        Response %in% c("No", "I didn't know about this") ~ -pct,
        TRUE ~ 0
      ),
      Response = factor(Response, levels = c("Yes", "Somewhat", "No", "I didn't know about this")),
      Question = factor(Question, levels = rev(names(question_labels)))
    )
}

# "English (41), French (5)" from a free-form language column
language_summary <- function(language) {
  short <- case_when(
    grepl("English", language) ~ "English",
    grepl("Fran", language)    ~ "French",
    grepl("Espa", language)    ~ "Spanish",
    TRUE                       ~ "Other"
  )
  counts <- sort(table(short), decreasing = TRUE)
  paste0(names(counts), " (", as.integer(counts), ")", collapse = ", ")
}

# ---- Results per round -----------------------------------------------------

read_survey <- function(rnd) {
  path <- file.path(cfg$dir_clean, "survey", paste0(rnd$id, ".csv"))
  read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
    mutate(across(everything(), trimws))
}

survey_stats <- function(rnd) {
  data <- read_survey(rnd)
  nps  <- compute_nps(data)
  sat  <- compute_satisfaction(data)
  val  <- compute_value_summary(data)

  # Offering with the highest share of "Yes" or "Somewhat" answers
  top_offering <- val %>%
    filter(Response %in% c("Yes", "Somewhat")) %>%
    group_by(Question) %>%
    summarise(pct = sum(pct), .groups = "drop") %>%
    slice_max(pct, n = 1, with_ties = FALSE)

  list(
    id        = rnd$id,
    label     = rnd$label,
    n         = nrow(data),
    languages = if ("Language" %in% names(data)) language_summary(data$Language) else rnd$languages_note,
    nps_summary = nps,
    nps_score   = round(nps_share(nps, "Promoter") - nps_share(nps, "Detractor")),
    promoters   = round(nps_share(nps, "Promoter"), 1),
    passives    = round(nps_share(nps, "Passive"), 1),
    detractors  = round(nps_share(nps, "Detractor"), 1),
    satisfaction = sat,
    sat_positive = sum(sat$pct[sat$Satisfaction %in% c("Very satisfied", "Somewhat satisfied")]),
    value        = val,
    top_offering_label = unname(question_labels[as.character(top_offering$Question)]),
    top_offering_pct   = top_offering$pct
  )
}

# Only rounds whose clean file exists are read, so a forum without survey exports (such as UAT)
# still renders; the Survey page then shows a note.
survey_rounds_present <- Filter(
  function(r) file.exists(file.path(cfg$dir_clean, "survey", paste0(r$id, ".csv"))),
  cfg$survey_rounds
)

survey_results <- setNames(
  lapply(survey_rounds_present, survey_stats),
  vapply(survey_rounds_present, function(r) r$id, character(1))
)

# ---- M&E survey editions on the Survey page ---------------------------------
# From the second half of 2026 the survey follows the M&E framework (R/me/me-survey.R): other questions,
# and the standard 0-10 Net Promoter Score. These helpers reuse the M&E calculation, so both pages
# show the same figures.

# Answer chart per question (key for me_survey_split()) and its title. The first two are shortened:
# the exact wording is in the survey export only.
me_survey_page_questions <- c(
  nps         = "How likely are you to recommend Collaboratory? (0 to 10)",
  connection  = "Have you made at least one new connection through Collaboratory?",
  collaborate = "Have you been able to find people to collaborate with through Collaboratory?",
  insight     = "Has engagement with Collaboratory improved your analytical work?",
  policy      = "Does participation in Collaboratory influence how you work to have more policy and response impact?")

# The Pulse survey's answer colors (custom_palette): No orange, the middle answer brand blue, Yes dark blue
me_survey_page_fills <- c(collab$cat1, collab$brand, collab$brand_stronger)

# Tab label of an edition: the month most of its answers came in ("December 2026"), else the edition
me_edition_tab_label <- function(responses, edition) {
  d <- responses$completed[responses$edition == edition & !is.na(responses$completed)]
  if (length(d) == 0) return(edition)
  month <- format(d, "%Y-%m")
  top <- names(sort(table(month), decreasing = TRUE))[1]
  format(as.Date(paste0(top, "-01")), "%B %Y")
}

# One edition's tab: responses, Net Promoter Score, and one answer bar per question
me_edition_tab <- function(responses, summary, edition) {
  s <- summary[summary$edition == edition, ]
  passives <- 100 - s$promoters - s$detractors
  cat("## ", me_edition_tab_label(responses, edition), "\n\n", sep = "")
  cat(sprintf("**%d responses** received", s$responses),
      if (s$non_members > 0) sprintf(", %d of them from non-members", s$non_members), ". ",
      "From this round on, the survey follows the M&E framework, with other questions than the ",
      "Community Pulse Survey.\n\n", sep = "")
  cat(sprintf("Collaboratory's **Net Promoter Score: %s** \u2014 Promoters (%s%%), Passives (%s%%), Detractors (%s%%).\n\n",
              round(s$nps), round(s$promoters, 1), round(passives, 1), round(s$detractors, 1)))
  r <- responses[responses$edition == edition, ]
  for (key in names(me_survey_page_questions)) {
    split <- me_survey_split(r, key)
    if (nrow(split) == 0) next
    print(me_plot_survey_split(split, fills = me_survey_page_fills) +
            labs(title = me_survey_page_questions[[key]]) +
            theme(axis.text.y = element_blank()))
    cat("\n\n")
  }
}
