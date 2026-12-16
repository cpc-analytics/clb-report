# Quarter grid of the M&E section. Requires config.R. Reads no data.
#
# Every quarter-end in the KPI history is a closed quarter (status "ok"); the running quarter is
# listed as "open".

library(dplyr)
library(tibble)
library(lubridate)

# Last day of the quarter that contains each date
quarter_end <- function(d) ceiling_date(floor_date(d, "quarter"), "quarter") - days(1)

# "Q3 2026"
quarter_label <- function(d) paste0("Q", quarter(d), " ", year(d))

# One row per quarter-end in the KPI history, plus the open quarter. The history's domain rows are
# at each quarter-end and the latest date; only real quarter-ends count.
history_quarters <- function(history, today = Sys.Date()) {
  dates <- sort(unique(history$date[history$measure == "domain"]))
  ends <- dates[dates == quarter_end(dates) & dates < today]
  starts <- unique(c(floor_date(ends, "quarter"), floor_date(today, "quarter")))
  tibble(quarter_start = starts) %>%
    mutate(
      quarter     = quarter_label(quarter_start),
      quarter_end = quarter_end(quarter_start),
      status      = if_else(quarter_end %in% ends, "ok", "open")
    )
}
