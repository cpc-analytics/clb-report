# Checks for the quarter grid, on made-up dates. No data files are read.
# Run from the project root: Rscript tests/test-quarters.R
suppressMessages({library(dplyr); library(tibble); library(lubridate)})
source(here::here("R", "shared", "config.R")); source(here::here("R", "shared", "quarters.R"))
d <- as.Date

stopifnot(quarter_end(d("2026-05-17")) == d("2026-06-30"), quarter_label(d("2026-10-02")) == "Q4 2026")

# quarter-ends in the history are closed quarters, the latest date (not a quarter-end) is not one,
# and the running quarter is "open"
hist <- tibble(date = d(c("2026-03-31", "2026-06-30", "2026-09-30", "2026-12-15")), measure = "domain")
q <- history_quarters(hist, today = d("2026-12-15"))
stopifnot(identical(q$quarter, c("Q1 2026", "Q2 2026", "Q3 2026", "Q4 2026")),
          identical(q$status, c("ok", "ok", "ok", "open")))
# downloaded on a quarter-end and rendered the same day: that quarter is still open
q2 <- history_quarters(tibble(date = d(c("2026-09-30", "2026-12-31")), measure = "domain"), today = d("2026-12-31"))
stopifnot(identical(q2$status, c("ok", "open")))

cat("quarters: all checks passed\n")
