# Questions that must never appear in the app's data.
#
# Sixteen August 2026 questions (wave STLU0016) were written for a partner and
# are not released (Steve's ruling D18, December 2026). The reference library
# still has them, so every builder that reads the library sources this file
# and drops them before writing anything.
#
# Used by build_question_catalog.R, build_question_results.R and
# build_published_graphs.R. data-raw/topics/ keeps its own copy of the list.

held_back_wave <- "STLU0016"
held_back_ids  <- c("ENG001", paste0("ENG002_m_", 1:5), sprintf("ENG%03d", 3:12))
stopifnot(length(held_back_ids) == 16)

# Drop held-back rows from a table with wave_code and variable columns.
drop_held_back <- function(df) {
  df[!(df$wave_code == held_back_wave & df$variable %in% held_back_ids), , drop = FALSE]
}
