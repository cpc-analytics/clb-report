# Counts the public repositories of the GitHub organisation (cfg$github_org) for the report, from
# GitHub's public API, and saves counts only (no names, logins or e-mail addresses):
#   Rscript scripts/github-stats.R
#
# Writes data/forum-stats/github-YYYY-MM-DD.csv with columns date, measure, value, for each
# quarter-end since cfg$github_first_year and for today:
#   repositories          public repositories created by the date (cfg$github_exclude left out)
#   stars, forks          stars and forks by the date (ones removed since are not counted)
#   contributors          people with a commit in the quarter (today: in the last 90 days)
#   active_repositories   repositories with a commit in the quarter (today: in the last 90 days)
#   commits               commits in the quarter (today: in the last 90 days)
# Commits are those on each repository's main branch. Works without a token: GitHub then allows 60
# requests an hour (the script asks only what it needs: forks where a repository has any, commits
# where it changed since the first quarter counted) and does not say when each star was given, so
# stars are today's total only. With GITHUB_TOKEN set (a personal token, no scopes needed) stars get
# their history too.

source(here::here("R", "shared", "config.R"))
source(here::here("R", "shared", "metrics.R"))
source(here::here("R", "shared", "quarters.R"))
suppressMessages({library(dplyr); library(lubridate)})

gh_get <- function(path, accept = "application/vnd.github+json") {
  url <- paste0("https://api.github.com", path)
  out <- list()
  token <- Sys.getenv("GITHUB_TOKEN")
  while (!is.null(url)) {
    h <- curl::new_handle()
    headers <- c(Accept = accept, `User-Agent` = "clb-report")
    if (nzchar(token)) headers <- c(headers, Authorization = paste("Bearer", token))
    curl::handle_setheaders(h, .list = as.list(headers))
    res <- curl::curl_fetch_memory(url, handle = h)
    if (res$status_code == 409) return(list())   # empty repository
    if (res$status_code == 401 && !nzchar(token)) return(NULL)   # needs a token
    if (res$status_code != 200) {
      msg <- tryCatch(jsonlite::fromJSON(rawToChar(res$content))$message, error = function(e) "")
      reset <- curl::parse_headers_list(res$headers)$`x-ratelimit-reset`
      when <- if (is.null(reset)) "" else format(as.POSIXct(as.numeric(reset), origin = "1970-01-01"), " Try again after %H:%M.")
      stop("GitHub answered ", res$status_code, " for ", path, ": ", msg, when, call. = FALSE)
    }
    out <- c(out, jsonlite::fromJSON(rawToChar(res$content), simplifyVector = FALSE))
    link <- curl::parse_headers_list(res$headers)$link
    url <- if (!is.null(link) && grepl('rel="next"', link)) sub('.*<([^>]+)>; rel="next".*', "\\1", link) else NULL
  }
  out
}

as_day <- function(x) as.Date(substr(vapply(x, function(v) if (is.null(v)) NA_character_ else v, ""), 1, 10))

github_counts <- function(today = Sys.Date(), first_year = cfg$github_first_year) {
  repos <- gh_get(sprintf("/orgs/%s/repos?type=public&per_page=100", cfg$github_org))
  repos <- Filter(function(r) !r$name %in% cfg$github_exclude && !isTRUE(r$fork), repos)
  since <- format(make_date(first_year, 1, 1) - 90)
  per_repo <- lapply(repos, function(r) {
    base <- sprintf("/repos/%s/%s", cfg$github_org, r$name)
    token <- nzchar(Sys.getenv("GITHUB_TOKEN"))
    stars <- if (token && r$stargazers_count > 0) gh_get(paste0(base, "/stargazers?per_page=100"), "application/vnd.github.star+json") else if (token) list() else NULL
    forks <- if (r$forks_count > 0) gh_get(paste0(base, "/forks?per_page=100")) else list()
    commits <- if (as.Date(substr(r$pushed_at, 1, 10)) >= as.Date(since)) gh_get(paste0(base, "/commits?per_page=100&since=", since)) else list()
    # who made each commit (login, or e-mail without a GitHub account), to count people
    who <- vapply(commits, function(cm) {
      id <- if (!is.null(cm$author$login)) cm$author$login else cm$commit$author$email
      if (is.null(id)) NA_character_ else id
    }, "")
    list(created = as_day(list(r$created_at)),
         stars = if (is.null(stars)) NULL else as_day(lapply(stars, `[[`, "starred_at")),
         star_total = r$stargazers_count,
         forks = as_day(lapply(forks, `[[`, "created_at")),
              commits = tibble(repo = r$name, day = as_day(lapply(commits, function(cm) cm$commit$author$date)), who = who))
  })
  # each person becomes a number; logins and e-mail addresses are dropped here and never saved
  commits <- bind_rows(lapply(per_repo, `[[`, "commits")) %>%
    mutate(person = as.integer(factor(who))) %>%
    select(-who)
  star_dates <- !any(vapply(per_repo, function(x) is.null(x$stars), TRUE))
  if (!star_dates) message("No GITHUB_TOKEN: stars for today only, none for past quarters.")
  stars_by <- function(d) {
    if (star_dates) return(sum(unlist(lapply(per_repo, function(x) sum(x$stars <= d, na.rm = TRUE)))))
    if (d == today) sum(vapply(per_repo, `[[`, 0, "star_total")) else NA_real_
  }
  starts <- seq(make_date(first_year, 1, 1), floor_date(today, "quarter") - 1, by = "quarter")
  dates <- tibble(date = c(quarter_end(starts), today), from = c(starts, today - 89))
  bind_rows(lapply(seq_len(nrow(dates)), function(i) {
    d <- dates$date[i]; f <- dates$from[i]
    in_period <- commits %>% filter(day >= f, day <= d)
    tibble(date = d,
           measure = c("repositories", "stars", "forks", "contributors", "active_repositories", "commits"),
           value = c(sum(vapply(per_repo, function(x) x$created <= d, TRUE)),
                     stars_by(d),
                     sum(unlist(lapply(per_repo, function(x) sum(x$forks <= d, na.rm = TRUE)))),
                     n_distinct(in_period$person),
                     n_distinct(in_period$repo),
                     nrow(in_period)))
  }))
}

if (sys.nframe() == 0) {
  out <- github_counts()
  stop_if_identifiers(out, "GitHub counts")
  path <- file.path(cfg$dir_forum_stats, sprintf("%s-%s.csv", cfg$github_file, format(Sys.Date())))
  dir.create(cfg$dir_forum_stats, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(out, path)
  cat(sprintf("%s: %d rows, %d dates (counts only).\n", path, nrow(out), n_distinct(out$date)))
}
