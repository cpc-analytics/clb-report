# Loads the KPI history (the kpi-history query) and the members figures taken from it. Reads
# data/forum-stats/ only. Defines:
#   kpi_history, history_date   kpi-history query download and the latest date in it
#   previous_date               the date a month before history_date (monthly comparisons)
#   today_domains               members per e-mail domain on history_date (email_domain, n)
#   today_members               one row per member on history_date with their groups (id, group_names)
#   total_users, users_joined_last_month

source(here::here("R", "shared", "config.R"))
source(here::here("R", "shared", "metrics.R"))
library(readr)
library(stringr)
library(lubridate)

source(here::here("R", "shared", "read-data.R"))

kpi_history   <- read_forum_query(cfg$forum_queries[["history"]])
kpi_history$date <- as.Date(kpi_history$date)
history_date  <- max(kpi_history$date)   # the query's own today (the file name can differ by a day)
previous_date <- history_date - cfg$posting_days

today_domains <- history_domains(kpi_history, history_date)
today_members <- group_members(kpi_history, history_date)
if (is.null(today_members)) {
  stop("kpi-history has no group counts. Run the current queries/kpi-history.sql in Data Explorer ",
       "and download it again.", call. = FALSE)
}

# Headline counts. A new member is an account created in the month up to history_date.
total_users             <- history_members(kpi_history, history_date)
users_joined_last_month <- total_users - history_members(kpi_history, previous_date)
