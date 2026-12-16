# Monthly signups, topics, posts and likes from the forum-daily query (day, measure, count; no
# member data). Requires read-data.R. Defines forum_daily, forum_stats_date,
# signups_monthly_filtered and combined_monthly.

library(dplyr)
library(tidyr)
library(lubridate)

forum_daily      <- read_forum_query(cfg$forum_queries[["daily"]])
forum_stats_date <- attr(forum_daily, "date")

# Monthly totals per measure, one column each (named in `cols`: column = measure). Only complete
# months: a month counts once the file is dated after its last day, so an unfinished month never
# shows as a drop.
monthly_totals <- function(daily, cols, as_of) {
  daily %>%
    filter(measure %in% cols, floor_date(as.Date(day), "month") %m+% months(1) <= as_of) %>%
    mutate(Month = floor_date(as.Date(day), "month"), measure = names(cols)[match(measure, cols)]) %>%
    group_by(Month, measure) %>%
    summarise(count = sum(count, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = measure, values_from = count, values_fill = 0) %>%
    bind_rows(tibble(!!!setNames(rep(list(numeric(0)), length(cols)), names(cols)))) %>%   # a measure with no rows: 0
    mutate(across(all_of(names(cols)), ~ coalesce(.x, 0))) %>%
    arrange(Month)
}

signups_monthly_filtered <- monthly_totals(forum_daily, c(Total_Signups = "signups"), forum_stats_date)
combined_monthly <- monthly_totals(forum_daily, c(Total_Posts = "posts", Total_Likes = "likes",
                                                  Total_Topics = "topics"), forum_stats_date)
