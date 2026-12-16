# File readers for the cleaned data. Requires config.R and metrics.R.
# Nothing here reads raw exports (see ingest-data.R).

library(readr)
library(stringr)
library(dplyr)

# Newest GitHub counts (scripts/github-stats.R): date, measure, value. NULL when there are none.
read_github <- function() {
  pattern <- paste0("^", cfg$github_file, "-(\\d{4}-\\d{2}-\\d{2})\\.csv$")
  files <- list.files(cfg$dir_forum_stats, pattern = pattern)
  if (length(files) == 0) return(NULL)
  df <- read_csv(file.path(cfg$dir_forum_stats, max(files)), show_col_types = FALSE)
  stop_if_unexpected(df, c("date", "measure", "value"), "GitHub counts")
  df$date <- as.Date(df$date)
  df
}

# Figures of one tool from the manual template's "Tool figures by quarter" sheet (cfg$me_manual_sheet):
# quarter ("Q3 2026"), measure, value. Rows without a number are left out; the two rows under the
# header (format and explanation) and the example row are skipped. NULL without the template or rows.
read_tool_figures <- function(tool, path = cfg$me_manual_workbook) {
  if (!file.exists(path) || !cfg$me_manual_sheet %in% readxl::excel_sheets(path)) return(NULL)
  raw <- readxl::read_excel(path, sheet = cfg$me_manual_sheet, col_types = "text")
  names(raw) <- sub(" \\*$", "", names(raw))
  out <- raw %>%
    transmute(tool = trimws(`Tool or source`), quarter = trimws(Quarter), measure = trimws(Measure),
              value = suppressWarnings(as.numeric(Value))) %>%
    filter(tolower(tool) == tolower(!!tool), grepl("^Q[1-4] \\d{4}$", quarter), !is.na(measure), !is.na(value)) %>%
    select(quarter, measure, value)
  if (nrow(out) == 0) NULL else out
}

# Top WordPress pages per quarter from the M&E data template (sheet cfg$me_pages_sheet, copied from
# Koko Analytics' Pages table): quarter, rank, page, page_type, visitors, pageviews. Rows without a
# page or visitors are skipped; NULL when there are none.
read_wordpress_pages <- function(path = cfg$me_manual_workbook) {
  if (!file.exists(path) || !cfg$me_pages_sheet %in% readxl::excel_sheets(path)) return(NULL)
  raw <- readxl::read_excel(path, sheet = cfg$me_pages_sheet, col_types = "text")
  names(raw) <- sub(" \\*$", "", names(raw))
  num <- function(x) suppressWarnings(as.numeric(x))
  out <- raw %>%
    transmute(quarter = trimws(Quarter), rank = num(Rank), page = trimws(Page), page_type = trimws(`Page type`),
              visitors = num(Visitors), pageviews = num(Pageviews)) %>%
    filter(grepl("^Q[1-4] \\d{4}$", quarter), !is.na(page), page != "", !is.na(visitors)) %>%
    arrange(quarter, rank)
  if (nrow(out) == 0) NULL else out
}

# Events from the M&E data template (sheet cfg$me_events_sheet), one row per event: date, title, type,
# organised_by, format, registered, attended. Rows without a date and the example row are skipped;
# NULL when there are none. Dates may be Excel dates or typed as DD/MM/YYYY.
read_events <- function(path = cfg$me_manual_workbook) {
  if (!file.exists(path) || !cfg$me_events_sheet %in% readxl::excel_sheets(path)) return(NULL)
  raw <- readxl::read_excel(path, sheet = cfg$me_events_sheet, col_types = "text")
  names(raw) <- sub(" \\*$", "", names(raw))
  num <- function(x) suppressWarnings(as.numeric(x))
  as_date <- function(x) {
    serial <- num(x)
    out <- as.Date(serial, origin = "1899-12-30")
    typed <- is.na(serial) & !is.na(x)
    out[typed] <- dplyr::coalesce(as.Date(x[typed], format = "%d/%m/%Y"), as.Date(x[typed], format = "%Y-%m-%d"))
    out
  }
  notes <- if ("Notes" %in% names(raw)) raw$Notes else NA_character_
  out <- raw %>%
    transmute(date = as_date(Date), title = Title, type = trimws(Type), organised_by = trimws(`Organised by`),
              format = trimws(Format), registered = num(Registered), attended = num(Attended),
              example = grepl("^Example row", notes)) %>%
    filter(!is.na(date), !example, date > as.Date("2000-01-01")) %>%
    select(-example) %>%
    arrange(date)
  if (nrow(out) == 0) NULL else out
}

# Newest download of a forum query (cfg$forum_queries) in data/forum-stats/, named
# <name>-YYYY-MM-DD.csv by ingest-data.R. The file date is kept as attribute "date".
read_forum_query <- function(name) {
  pattern <- paste0("^", name, "-(\\d{4}-\\d{2}-\\d{2})\\.csv$")
  files <- list.files(cfg$dir_forum_stats, pattern = pattern)
  if (length(files) == 0) {
    stop("No ", name, " download in ", cfg$dir_forum_stats, ". Run queries/", name,
         ".sql in Data Explorer and save the result there.", call. = FALSE)
  }
  dates <- as.Date(str_match(files, pattern)[, 2])
  df <- read_csv(file.path(cfg$dir_forum_stats, files[which.max(dates)]), show_col_types = FALSE)
  stop_if_identifiers(df, name)
  attr(df, "date") <- max(dates)
  df
}

# Latest date of the kpi-history download, formatted for page headers
latest_data_date_label <- function() fmt_date(max(as.Date(read_forum_query(cfg$forum_queries[["history"]])$date)))

# Named institutions for e-mail domains: data/reference/domain-institutions.csv (columns domain,
# institution; other columns are ignored). NULL when the file is absent. Rows with no institution
# yet are dropped unless only_named = FALSE. who.int and personal mail providers are handled in
# me-calc.R (institution_of) and need no row here.
read_domain_institutions <- function(only_named = TRUE) {
  path <- file.path(cfg$dir_reference, "domain-institutions.csv")
  if (!file.exists(path)) return(NULL)
  ref <- read_csv(path, show_col_types = FALSE)
  if (!all(c("domain", "institution") %in% names(ref))) {
    stop("domain-institutions.csv needs the columns 'domain' and 'institution'.", call. = FALSE)
  }
  ref <- ref %>% filter(!is.na(domain))
  if (only_named) ref <- ref %>% filter(!is.na(institution))
  ref
}
