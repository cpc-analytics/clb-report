# Ingest step: every new file goes into data/raw/. This script moves the forum query downloads to
# data/forum-stats/ and turns the other exports (country files, surveys) into the minimised files the
# report reads.
#
# Run after saving new files, before rendering anything:
#   Rscript scripts/ingest-data.R               # new files only
#   Rscript scripts/ingest-data.R --force       # rebuild every clean file
#   Rscript scripts/ingest-data.R --delete-raw  # also delete raw files once ingested
#
# data/raw/ (or CLB_RAW_DIR) is read here and nowhere else. Only the columns the
# report needs are carried over.

source(here::here("R", "shared", "config.R"))
source(here::here("R", "shared", "metrics.R"))
library(readr)
library(stringr)

# ---- Transformations (pure, no file access) --------------------------------

# Survey export: keep only the configured answer columns (by position)
minimize_survey <- function(raw, rnd) {
  keep <- rnd$columns
  if (!is.na(rnd$language)) keep <- c(Language = rnd$language, keep)
  if (max(keep) > ncol(raw)) {
    stop("Survey '", rnd$id, "' has ", ncol(raw), " columns, expected at least ", max(keep),
         ". Update survey_rounds in config.R.", call. = FALSE)
  }
  out <- raw[-1, unname(keep)]          # row 1 is the header
  names(out) <- names(keep)
  check_survey_answers(out, rnd)
  out
}

# Guards against a shifted column layout: answer columns must hold recognised answers.
# Languages other than English may appear, so a few unrecognised values are tolerated.
survey_answer_sets <- list(
  Satisfaction = c("Very dissatisfied", "Somewhat dissatisfied", "Neutral",
                   "Somewhat satisfied", "Very satisfied"),
  Recommended  = c("Very likely", "Somewhat likely", "Neutral", "Somewhat unlikely",
                   "Somewhat Unlikely", "Very unlikely"),
  value        = c("Yes", "Somewhat", "No", "I didn't know about this")
)

check_survey_answers <- function(out, rnd) {
  for (col in setdiff(names(out), "Language")) {
    set <- if (col %in% names(survey_answer_sets)) survey_answer_sets[[col]] else survey_answer_sets$value
    vals <- trimws(out[[col]])
    vals <- vals[!is.na(vals) & vals != ""]
    if (length(vals) > 0 && mean(vals %in% set) < 0.8) {
      stop("Survey '", rnd$id, "': column '", col, "' does not look like answers to that question. ",
           "The export layout may have changed. Check survey_rounds in config.R.", call. = FALSE)
    }
  }
  invisible(out)
}

# M&E survey export (tab cfg$me_survey_tab of data/raw/survey-<YY>H<N>.xlsx): only the
# answer columns in cfg$me_survey_questions, found by the start of the question and renamed. Every
# other column (e-mail, name, contact, free text) is dropped here. Rows without an Id (guidance
# lines) are dropped; the completion time is reduced to a date. Stops if a kept value looks like an
# e-mail address, so a shifted layout cannot carry one into data/clean/.
minimize_me_survey <- function(raw, what = "survey") {
  heads <- trimws(gsub("\\s+", " ", names(raw)))
  qs <- cfg$me_survey_questions
  pick <- vapply(qs, function(q) {
    hit <- which(startsWith(tolower(heads), tolower(q)))
    if (length(hit) == 0) NA_integer_ else hit[1]
  }, integer(1))
  if (anyNA(pick)) {
    stop(what, ": no column starting with: ", paste(sprintf("\"%s\"", qs[is.na(pick)]), collapse = "; "),
         ".\nColumns in the tab: ", paste(sprintf("\"%s\"", heads), collapse = "; "),
         "\nUpdate me_survey_questions in R/shared/config.R.", call. = FALSE)
  }
  out <- tibble::as_tibble(stats::setNames(lapply(pick, function(j) raw[[j]]), names(pick)))
  completed <- out$completed
  out$completed <- if (inherits(completed, c("POSIXct", "Date"))) as.Date(completed) else
    suppressWarnings(as.Date(as.POSIXct(as.character(completed), tz = "UTC")))
  out <- out %>%
    dplyr::mutate(dplyr::across(-completed, ~ dplyr::na_if(trimws(as.character(.x)), ""))) %>%
    dplyr::filter(!is.na(suppressWarnings(as.integer(id))))
  has_mail <- vapply(out, function(x) any(grepl("[^@\\s]+@[^@\\s]+\\.[A-Za-z]", as.character(x), perl = TRUE)), logical(1))
  if (any(has_mail)) {
    stop(what, ": column(s) ", paste(names(out)[has_mail], collapse = ", "),
         " hold an e-mail address. The export layout may have changed; nothing was written.", call. = FALSE)
  }
  stop_if_identifiers(out, what)
  out
}

# Country file: one row per country with its number of members, largest first. Members whose country
# is not known stay in one row of their own ("-" or empty)
minimize_geo <- function(raw) {
  if (!"country" %in% names(raw)) stop("Geo file has no 'country' column.", call. = FALSE)
  raw %>% count(country, name = "members", sort = TRUE)
}

# ---- File handling ---------------------------------------------------------

write_clean <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_csv(df, path)
}

# A raw file is (re)ingested when there is no clean file yet, or the raw file's date differs from the
# clean file's (which is given the raw file's date when written): a replaced raw file is picked up
# even when its date is older, as after a copy that keeps the original date
needs_ingest <- function(raw, clean, force = FALSE) {
  force || !file.exists(clean) || abs(as.numeric(difftime(file.mtime(raw), file.mtime(clean), units = "secs"))) > 1
}

# Applies `fn` to each raw file, writing the result under dir_clean.
# Returns the raw files whose clean version is up to date.
ingest_files <- function(files, out_path, read_fn, fn, force, label) {
  done <- character(0)
  for (f in files) {
    out <- out_path(f)
    if (!needs_ingest(f, out, force)) {
      message(label, ": ", basename(f), " already ingested, skipped")
      done <- c(done, f)
      next
    }
    raw   <- read_fn(f)
    clean <- fn(raw, f)
    write_clean(clean, out)
    Sys.setFileTime(out, file.mtime(f))
    message(label, ": ", basename(f), " -> ", nrow(clean), " rows kept of ", nrow(raw),
            " (", ncol(clean), " columns)")
    done <- c(done, f)
  }
  done
}


# Standard name (<query>-YYYY-MM-DD.csv) for a forum query download, such as
# kpi-history@collaboratory-who-int-2026-12-14.dcqresult.csv, or NA if not recognised. A file that
# already has the standard name keeps it.
# The query names are cfg$forum_queries.
forum_query_name <- function(file) {
  for (query in cfg$forum_queries) {
    m <- str_match(file, paste0("^", query, "(?:@.*)?-(\\d{4}-\\d{2}-\\d{2})(?:\\.dcqresult)?\\.csv$"))
    if (!is.na(m[1, 1])) return(sprintf("%s-%s.csv", query, m[1, 2]))
  }
  NA_character_
}

# Renames the downloads in `dir` that `name_fn` recognises. Never overwrites an existing file.
rename_downloads <- function(dir, name_fn, label) {
  if (!dir.exists(dir)) return(invisible(character(0)))
  files <- list.files(dir, pattern = "\\.csv$")
  new   <- vapply(files, name_fn, character(1), USE.NAMES = FALSE)
  todo  <- !is.na(new) & new != files
  for (i in which(todo)) {
    if (file.exists(file.path(dir, new[i]))) {
      message(label, ": ", files[i], " not renamed, ", new[i], " already exists")
      todo[i] <- FALSE
      next
    }
    file.rename(file.path(dir, files[i]), file.path(dir, new[i]))
    message(label, ": ", files[i], " -> ", new[i])
  }
  invisible(new[todo])
}

# Renames freshly downloaded forum query results to the names R/shared/read-data.R expects
standardize_forum_queries <- function(dir = cfg$dir_forum_stats) rename_downloads(dir, forum_query_name, "forum query")

# Moves the forum query downloads in `from` to `to`, under their standard names. Never overwrites an
# existing file; every other file is left where it is.
move_forum_queries <- function(from = cfg$dir_raw, to = cfg$dir_forum_stats) {
  files <- list.files(from, pattern = "\\.csv$")
  new   <- vapply(files, forum_query_name, character(1), USE.NAMES = FALSE)
  files <- files[!is.na(new)]
  new   <- new[!is.na(new)]
  moved <- character(0)
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(files)) {
    if (file.exists(file.path(to, new[i]))) {
      message("forum query: ", files[i], " not moved, ", new[i], " already exists in ", basename(to), "/")
      next
    }
    # copy, then remove: a rename fails when `from` is on another disk
    if (!file.copy(file.path(from, files[i]), file.path(to, new[i]), copy.date = TRUE)) {
      stop("Could not copy ", files[i], " to ", to, call. = FALSE)
    }
    file.remove(file.path(from, files[i]))
    message("forum query: ", files[i], " -> ", basename(to), "/", new[i])
    moved <- c(moved, new[i])
  }
  invisible(moved)
}

# Full paths of the exports in the raw folder that match `pattern`. Its survey/ subfolder is read
# too; a file present in both is taken from the raw folder itself.
raw_exports <- function(pattern, dir = cfg$dir_raw) {
  files <- unlist(lapply(c(dir, file.path(dir, "survey")), list.files, pattern = pattern, full.names = TRUE))
  files <- as.character(files)
  files[!duplicated(basename(files))]
}

# Clean survey files used to be in data/clean/survey/: moves them up to data/clean/ and removes the
# empty folder. Never overwrites an existing file.
flatten_clean_surveys <- function(dir = cfg$dir_clean) {
  old <- file.path(dir, "survey")
  if (!dir.exists(old)) return(invisible(character(0)))
  files <- list.files(old, pattern = "\\.csv$")
  files <- files[!file.exists(file.path(dir, files))]
  moved <- files[file.rename(file.path(old, files), file.path(dir, files))]
  if (length(moved) > 0) message("survey: moved to clean/: ", paste(moved, collapse = ", "))
  if (length(setdiff(list.files(old, all.files = TRUE, no.. = TRUE), ".DS_Store")) == 0) unlink(old, recursive = TRUE)
  invisible(moved)
}

# Country files in `dir` from before they held counts (one row per member, column country only) are
# rewritten as counts. They keep their date, so the raw file is not read again.
count_old_geo <- function(dir = cfg$dir_clean) {
  for (f in list.files(dir, pattern = "^geo-country.*\\.csv$", full.names = TRUE)) {
    old <- read_csv(f, show_col_types = FALSE)
    if (!identical(names(old), "country")) next
    date <- file.mtime(f)
    new <- minimize_geo(old)
    write_clean(new, f)
    Sys.setFileTime(f, date)
    message("geo: ", basename(f), " now has one row per country (", nrow(new), " rows)")
  }
}

# Forum query downloads are cumulative, not snapshots: the newest file of each
# kind holds everything the older ones do. Keeps the newest (by the date in the name), removes
# the rest, and returns the removed file names. `kinds` are the file name starts.
prune_superseded <- function(dir, kinds, label) {
  removed <- character(0)
  if (!dir.exists(dir)) return(invisible(removed))
  for (kind in kinds) {
    pattern <- paste0("^", kind, "-(\\d{4}-\\d{2}-\\d{2})\\.csv$")
    files <- list.files(dir, pattern = pattern)
    if (length(files) < 2) next
    dates <- str_match(files, pattern)[, 2]     # ISO dates sort as text
    old   <- files[dates < max(dates)]
    file.remove(file.path(dir, old))
    message(label, ": removed older ", paste(old, collapse = ", "), " (kept ", kind, "-", max(dates), ".csv)")
    removed <- c(removed, old)
  }
  invisible(removed)
}

ingest_all <- function(force = FALSE, delete_raw = FALSE) {
  if (!dir.exists(cfg$dir_raw)) {
    if (nzchar(Sys.getenv("CLB_RAW_DIR"))) stop("Raw folder not found: ", cfg$dir_raw, call. = FALSE)
    dir.create(cfg$dir_raw, recursive = TRUE)
  }
  standardize_forum_queries()
  move_forum_queries()
  prune_superseded(cfg$dir_forum_stats, c(cfg$forum_queries, cfg$github_file), "forum query")
  flatten_clean_surveys()
  count_old_geo()
  ingested <- character(0)

  geo <- raw_exports("^output_with_country(_\\d{4}_q[1-4]|_q[1-4])?\\.csv$")
  ingested <- c(ingested, ingest_files(
    geo,
    out_path = function(f) file.path(cfg$dir_clean, sub("^output_with_country", "geo-country", basename(f))),
    read_fn  = function(f) read_csv(f, show_col_types = FALSE),
    fn       = function(raw, f) minimize_geo(raw),
    force = force, label = "geo"))

  for (rnd in cfg$survey_rounds) {
    f <- raw_exports(paste0("^", str_escape(rnd$raw), "$"))
    if (length(f) == 0) {
      message("survey: ", rnd$raw, " not found, skipped")
      next
    }
    ingested <- c(ingested, ingest_files(
      f,
      out_path = function(f) file.path(cfg$dir_clean, paste0(rnd$id, ".csv")),
      read_fn  = function(f) read_csv(f, col_names = FALSE, col_types = cols(.default = "c"),
                                      locale = locale(encoding = "UTF-8"), show_col_types = FALSE),
      fn       = function(raw, f) minimize_survey(raw, rnd),
      force = force, label = "survey"))
  }

  me_survey <- raw_exports(cfg$me_survey_file)
  me_survey <- me_survey[grepl("\\.xlsx$", me_survey)]
  ingested <- c(ingested, ingest_files(
    me_survey,
    out_path = function(f) file.path(cfg$dir_clean, sub("\\.xlsx$", ".csv", basename(f))),
    read_fn  = function(f) {
      tabs <- readxl::excel_sheets(f)
      if (!cfg$me_survey_tab %in% tabs) {
        stop(basename(f), " has no tab \"", cfg$me_survey_tab, "\" (tabs: ", paste(tabs, collapse = ", "), ").",
             call. = FALSE)
      }
      readxl::read_excel(f, sheet = cfg$me_survey_tab)
    },
    fn       = function(raw, f) minimize_me_survey(raw, basename(f)),
    force = force, label = "me survey"))

  if (delete_raw && length(ingested) > 0) {
    file.remove(ingested)
    message("Deleted ", length(ingested), " raw file(s).")
  }
  invisible(ingested)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  ingest_all(force = "--force" %in% args, delete_raw = "--delete-raw" %in% args)
}
