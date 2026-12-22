# Checks for the ingest step on made-up data: the column guards, surveys, country files and
# download names. Run from the project root: Rscript tests/test-ingest.R
suppressMessages({library(dplyr); library(tidyr); library(tibble)})
source(here::here("scripts", "ingest-data.R"))
r <- tryCatch(stop_if_identifiers(tibble(email = "x")), error = function(e) "blocked"); stopifnot(r == "blocked")
# survey + geo
sv <- tibble(a = c("h", "1", "2"), b = c("h","x","y"), c = c("h","1","2"), d=c("h","1","2"), e=c("h","1","2"), f=c("h","en","fr"), g=c("Sat","Very satisfied","Neutral"),
             h = c("Rec","Very likely","Neutral"), i=c("n","Yes","No"), j=c("a","Yes","No"), k=c("e","Yes","No"), l=c("ac","Yes","No"), m=c("kn","Yes","No"), n=c("in","Yes","No"))
s <- minimize_survey(sv, cfg$survey_rounds[[2]]); stopifnot(names(s)[1] == "Language", nrow(s) == 2)
geo_c <- minimize_geo(tibble(ip = "1.2.3.4", country = c("X", "Y", "X", "-", NA)))
stopifnot(identical(names(geo_c), c("country", "members")), geo_c$country[1] == "X", geo_c$members[1] == 2, sum(geo_c$members) == 5)
# M&E survey (All tab): answer columns found by the start of the question; e-mail, name, contact
# and free text dropped; guidance rows dropped; completion time reduced to a date
me_heads <- c("Id", "Start time", "Completion time", "Email", "Name", "Language",
              "Are you a member of Collaboratory? \n(Do you have a Collaboratory account) \n",
              "How likely are you to recommend Collaboratory to a colleague or peer?",
              "Have you made at least one new connection through Collaboratory? \nBy connection we mean\u2026",
              "Have you been able to find people to collaborate with through Collaboratory?",
              "Has engagement with Collaboratory improved your analytical work in any of the following ways? \n\u2026",
              "Does participation in Collaboratory influence how you work to have more policy and response impact? \n",
              "What has been the benefit of Collaboratory for you?", "Please describe one example\u2026",
              "Is there anything else you would like to share? ", "Could we contact you\u2026",
              "Email address")
me_raw <- tibble(
  a = c("Number: whole number", 1:3), b = NA, c = c(NA, as.character(as.POSIXct("2026-11-01 10:00:00", tz = "UTC") + 0:2 * 86400)),
  e = c(NA, rep("someone@example.org", 3)), f = c(NA, "A Person", NA, NA), g = "English",
  h = c(NA, "Yes", "No", "Yes"), i = c(NA, 10, 6, 8), j = c(NA, "Yes", "No", "Yes"),
  k = c(NA, "Yes", "No", "Not looking for collaborators"), l = c(NA, "Time savings", "None", "Other"),
  m = c(NA, "Yes", "Not Sure", "No"), n = NA, o = c(NA, "private text", NA, NA), p = NA,
  q = c(NA, "Yes, a.person@example.org", NA, NA), r = c(NA, "a.person@example.org", NA, NA))
names(me_raw) <- me_heads
ms <- minimize_me_survey(me_raw)
stopifnot(identical(names(ms), names(cfg$me_survey_questions)), nrow(ms) == 3,
          inherits(ms$completed, "Date"), ms$completed[1] == as.Date("2026-11-01"),
          !any(grepl("@", unlist(lapply(ms, as.character)))), identical(ms$nps, c("10", "6", "8")))
# a missing question stops with the tab's columns listed; an e-mail in a kept column stops
r <- tryCatch(minimize_me_survey(me_raw[, -8]), error = function(e) conditionMessage(e))
stopifnot(grepl("How likely are you to recommend", r), grepl("Columns in the tab", r))
bad <- me_raw; bad[[10]][2] <- "me@example.org"
r <- tryCatch(minimize_me_survey(bad), error = function(e) "blocked"); stopifnot(r == "blocked")
# refuses unexpected columns on read
r <- tryCatch(stop_if_unexpected(tibble(country = "X", user_email = "x"), "country"), error = function(e) "blocked"); stopifnot(r == "blocked")
# a shifted survey layout is caught
shifted <- tibble(Language = "x", Satisfaction = rep("free text", 5), Recommended = "Very likely", Network = "Yes", Analysis = "Yes",
                  Events = "Yes", Access = "Yes", Knowledge = "Yes", Interaction = "Yes")
r <- tryCatch(check_survey_answers(shifted, cfg$survey_rounds[[2]]), error = function(e) "blocked"); stopifnot(r == "blocked")
# a replaced raw file with the same name is picked up again, newer or older; an unchanged one is not
raw_f <- tempfile(); clean_f <- tempfile(); writeLines("a", clean_f); Sys.setFileTime(clean_f, Sys.time() - 100); writeLines("b", raw_f)
stopifnot(needs_ingest(raw_f, clean_f), needs_ingest(raw_f, tempfile()))
Sys.setFileTime(clean_f, file.mtime(raw_f)); stopifnot(!needs_ingest(raw_f, clean_f), needs_ingest(raw_f, clean_f, force = TRUE))
Sys.setFileTime(raw_f, Sys.time() - 1e6); stopifnot(needs_ingest(raw_f, clean_f))
# ingest_files gives the clean file the raw file's date, so a second run skips it
src <- tempfile(fileext = ".txt"); writeLines("x", src); Sys.setFileTime(src, Sys.time() - 5e5); dst <- tempfile()
ingest_files(src, function(f) dst, function(f) tibble(v = 1), function(raw, f) raw, force = FALSE, label = "test")
stopifnot(!needs_ingest(src, dst))
# download names are standardised
stopifnot(identical(forum_query_name("kpi-history@collaboratory-who-int-2026-12-14.dcqresult.csv"), "kpi-history-2026-12-14.csv"),
          identical(forum_query_name("forum-daily@x-y-2026-12-14.dcqresult.csv"), "forum-daily-2026-12-14.csv"),
          identical(forum_query_name("communities-2026-12-14.csv"), "communities-2026-12-14.csv"),
          is.na(forum_query_name("repositories.csv")), is.na(forum_query_name("topics-261020-092144.csv")))
# forum query downloads move out of the raw folder; other files stay, nothing is overwritten
raw_d <- tempfile("raw"); dir.create(file.path(raw_d, "survey"), recursive = TRUE); fs_d <- tempfile("forum-stats")
writeLines("new", file.path(raw_d, "kpi-history@x-y-2026-12-14.dcqresult.csv"))
file.create(file.path(raw_d, c("communities-2026-12-14.csv", "output_with_country.csv", "pulse-survey-2025-06.csv")))
suppressMessages(move_forum_queries(raw_d, fs_d))
stopifnot(setequal(list.files(fs_d), c("kpi-history-2026-12-14.csv", "communities-2026-12-14.csv")),
          readLines(file.path(fs_d, "kpi-history-2026-12-14.csv")) == "new",
          setequal(list.files(raw_d), c("output_with_country.csv", "pulse-survey-2025-06.csv", "survey")))
writeLines("again", file.path(raw_d, "kpi-history@x-y-2026-12-14.dcqresult.csv"))
suppressMessages(move_forum_queries(raw_d, fs_d))
stopifnot(readLines(file.path(fs_d, "kpi-history-2026-12-14.csv")) == "new",
          file.exists(file.path(raw_d, "kpi-history@x-y-2026-12-14.dcqresult.csv")))
# surveys are found in the raw folder and its survey/ subfolder, once each
file.create(file.path(raw_d, "survey", c("pulse-survey-2025-06.csv", "survey-26H2.xlsx")))
stopifnot(identical(raw_exports("^pulse-survey-2025-06\\.csv$", raw_d), file.path(raw_d, "pulse-survey-2025-06.csv")),
          identical(raw_exports(cfg$me_survey_file, raw_d), file.path(raw_d, "survey", "survey-26H2.xlsx")),
          length(raw_exports("^nothing$", raw_d)) == 0)
# clean surveys move up from the old survey/ subfolder, which is then removed; nothing is overwritten
cl_d <- tempfile("clean"); dir.create(file.path(cl_d, "survey"), recursive = TRUE)
writeLines("old", file.path(cl_d, "survey", "2025-06.csv")); writeLines("m", file.path(cl_d, "survey", "survey-26H2.csv"))
writeLines("kept", file.path(cl_d, "2025-06.csv"))
suppressMessages(flatten_clean_surveys(cl_d))
stopifnot(readLines(file.path(cl_d, "2025-06.csv")) == "kept", file.exists(file.path(cl_d, "survey-26H2.csv")),
          identical(list.files(file.path(cl_d, "survey")), "2025-06.csv"))
invisible(file.remove(file.path(cl_d, "survey", "2025-06.csv"))); flatten_clean_surveys(cl_d)
stopifnot(!dir.exists(file.path(cl_d, "survey")))
# country files with one row per member are rewritten as counts, once, and keep their date
write_csv(tibble(country = c("X", "Y", "X", "-")), file.path(cl_d, "geo-country.csv"))
Sys.setFileTime(file.path(cl_d, "geo-country.csv"), as.POSIXct("2026-12-01")); suppressMessages(count_old_geo(cl_d))
geo_f <- readLines(file.path(cl_d, "geo-country.csv")); count_old_geo(cl_d)
stopifnot(identical(geo_f, c("country,members", "X,2", "-,1", "Y,1")),
          identical(geo_f, readLines(file.path(cl_d, "geo-country.csv"))),
          file.mtime(file.path(cl_d, "geo-country.csv")) == as.POSIXct("2026-12-01"))
# only the newest file of each kind is kept; other files are left alone
d <- file.path(tempfile("prune")); dir.create(d)
file.create(file.path(d, c("posts-2026-10-06.csv", "posts-2026-10-27.csv", "posts-2026-10-20.csv",
                           "likes-2026-10-20.csv", "notes.csv")))
gone <- suppressMessages(prune_superseded(d, c("posts", "likes"), "test"))
stopifnot(setequal(gone, c("posts-2026-10-06.csv", "posts-2026-10-20.csv")),
          setequal(list.files(d), c("posts-2026-10-27.csv", "likes-2026-10-20.csv", "notes.csv")))
cat("INGEST OK\n")
