# Keeps the domain-to-institution reference table up to date, so it can be filled in over time.
#
#   Rscript scripts/domain-worklist.R            # list every domain of today's members
#   Rscript scripts/domain-worklist.R --min=2    # only domains with at least 2 members
#
# Reads the e-mail domains of the latest date in the kpi-history download and writes
# data/reference/domain-institutions.csv:
#   domain       e-mail domain
#   institution  the name to show; fill in the blanks. Rows already filled are never changed.
#   members      members with this domain on that date (a helper, ignored by the report)
# New domains are added with a blank institution, or with a suggestion from R/me/domain-seed.R when
# the seed knows the domain. Blank rows are ignored when the report is built. A row also covers
# the domain's subdomains (a row for ox.ac.uk covers ndm.ox.ac.uk). who.int and personal mail
# providers need no row. The file stays local (data/ is not tracked). It prints counts only.

source(here::here("R", "shared", "config.R"))
source(here::here("R", "shared", "metrics.R"))
source(here::here("R", "shared", "read-data.R"))
source(here::here("R", "me", "domain-seed.R"))
source(here::here("R", "shared", "quarters.R"))
source(here::here("R", "me", "load.R"))
library(readr)

worklist <- function(min_members = 1) {
  history <- read_forum_query(cfg$forum_queries[["history"]])
  history$date <- as.Date(history$date)
  on <- max(history$date)
  domains <- history_domains(history, on)

  out <- domain_worklist(domains, read_domain_institutions(only_named = FALSE),
                         seed = domain_institution_seed, min_members = min_members)
  path <- file.path(cfg$dir_reference, "domain-institutions.csv")
  write_csv(out, path, na = "")

  cat(sprintf("kpi-history %s: %d domains of members.\n", format(on), nrow(domains)))
  cat(sprintf("%s: %d rows, %d named, %d still blank.\n", path, nrow(out),
              sum(!is.na(out$institution)), sum(is.na(out$institution))))
  invisible(out)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  min_arg <- sub("^--min=", "", args[grepl("^--min=", args)])
  worklist(if (length(min_arg) == 1) as.numeric(min_arg) else 1)
}
