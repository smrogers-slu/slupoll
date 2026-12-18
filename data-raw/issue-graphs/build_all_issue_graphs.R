# Build the data for the dashboard's trend tabs (Issue Ratings, Approval Ratings,
# Policy Trends).
#
# Runs build_issue_graphs.R once per issue, then saves four small tables in
# apps/question-search/data, which the dashboard app reads:
#   issue_trend_questions.csv  one row per graph: title, wording, notes
#   issue_trend_polls.csv      one row per graph per poll: question ID, margin of error
#   issue_trend_results.csv    weighted percents by poll and group (blank when
#                              fewer than 31 people in the group were asked)
#   poll_dates.csv             field dates of every poll, for the timeline
#
# Run from the repo root:  Rscript data-raw/issue-graphs/build_all_issue_graphs.R
# Then regenerate the app's manifest and push (see CLAUDE.md).
# To add an issue: write its "series - <Issue>.csv" and add it below, with the
# dashboard tab it goes in ("Issue Ratings", "Approval Ratings" or "Policy Trends"; a new name
# here makes a new tab).

issues <- c("Issue Ratings"    = "Issue Ratings",
            # Approval ratings (Aditi, December 18, 2026): one tab, with a menu
            # of current and past officeholders; current comes first.
            "Current Officeholders" = "Approval Ratings",
            "Past Officeholders"    = "Approval Ratings",
            "Abortion"         = "Policy Trends",
            "Guns"             = "Policy Trends",
            "Transgender care" = "Policy Trends")
# Issues whose published Issue Summary has another name (for the check).
published_names <- c("Transgender care" = "LGBTQ")

questions <- list(); poll_rows <- list(); result_rows <- list()
for (issue_name in names(issues)) {
  published_summary <- if (issue_name %in% names(published_names)) published_names[[issue_name]] else issue_name
  source(file.path("data-raw", "issue-graphs", "build_issue_graphs.R"))
  questions[[issue_name]]   <- cbind(issue_group = issues[[issue_name]], issue_questions)
  poll_rows[[issue_name]]   <- issue_polls
  result_rows[[issue_name]] <- issue_results
}

app_data <- file.path("apps", "question-search", "data")
save_table <- function(x, name) {
  write.csv(x, file.path(app_data, name), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
save_table(bind_rows(questions), "issue_trend_questions.csv")
save_table(bind_rows(poll_rows), "issue_trend_polls.csv")
save_table(bind_rows(result_rows), "issue_trend_results.csv")
save_table(transmute(polls, wave_code, wave_name, field_label, field_mid = format(field_mid)), "poll_dates.csv")
# The filter menu's groups, in order.
save_table(bind_rows(lapply(names(breakdowns), function(b)
  data.frame(filter = b, group = breakdowns[[b]], group_order = seq_along(breakdowns[[b]])))),
  "issue_trend_groups.csv")
message("Saved the Issue Trends tables in ", app_data)
