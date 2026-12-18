# Build the list of questions that have a published graph, and the address of
# each poll's crosstabs on the poll website.
#
# What this does:
#   The poll's graph pipeline keeps one "Graph Information" file per wave
#   listing every question a graph was drawn for. This script reads those
#   files (06 Crosswalk Sources/Graph Information) and saves a small table:
#   wave, question ID and the graph's title (published_graphs.csv).
#   It also saves each wave's crosstabs PDF address (crosstab_links.csv),
#   which the app links to from every question in that wave.
#
# What it cannot do:
#   The library does not record the web address of each individual graph, so
#   the app links to the wave's crosstabs, not to the exact graph. Not every
#   question is in the crosstabs.
#
# When to run it: when a Graph Information file is added or changed, or a new
# wave's crosstabs are posted.
#   From the repo root:  source("data-raw/build_published_graphs.R")

library(dplyr)
# The 16 held-back partner questions (never written to the app).
source("data-raw/held_back.R")

library_dir <- Sys.getenv(
  "SLUPOLL_LIBRARY",
  unset = path.expand("~/Dropbox/Dashboard/RA Reference Library")
)
gi_dir <- file.path(library_dir, "06 Crosswalk Sources", "Graph Information")
if (!dir.exists(gi_dir)) {
  stop("Cannot find the Graph Information folder at:\n  ", gi_dir,
       "\nSet SLUPOLL_LIBRARY to the RA Reference Library folder.")
}

catalog <- read.csv("apps/question-search/data/question_catalog.csv",
                    stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
waves <- distinct(catalog, wave_code, wave_name)
out_path <- "apps/question-search/data/published_graphs.csv"

# Crosstabs PDFs on the poll website, one per wave. Sources (checked
# December 3, 2026, every address answers with a PDF):
#   - June 2020 to February 2023, August 2023, August 2024, February 2025: the
#     addresses cited in the library's Issue Summary Results files.
#   - February 2024: linked from that poll's results page on the website.
#   - February 2026: the reweighted "v2" file, the same one as in the library's
#     04 Published Results/Crosstabs, linked from that poll's results page.
#   - August 2026: linked from the poll website (same file name as the copy in
#     04 Published Results/Crosstabs).
site <- "https://www.slu.edu/research/research-institute/big-ideas/slu-poll/"
crosstabs <- data.frame(
  wave_name = c("June 2020", "October 2020", "July 2021", "August 2022",
                "February 2023", "August 2023", "February 2024", "August 2024",
                "February 2025", "February 2026", "August 2026"),
  crosstab_url = paste0(site, c(
    "data-archive/june-2020-poll/crosstabs/slu-poll-june2020-full-crosstabs.pdf",
    "data-archive/october-2020-poll/-pdf/slu-poll-october-2020-crosstabs.pdf",
    "data-archive/july-2021-poll/-pdf/slu-poll-july2021-crosstabresults.pdf",
    "data-archive/august-2022-poll/-pdf/slu-poll-august-2022-crosstabs.pdf",
    "data-archive/february-2023-poll/-pdf/slu-poll-february2023-results-crosstabs.pdf",
    "data-archive/august-2023-poll/-pdf/slu-poll-august-2023-results-crosstabs.pdf",
    "data-archive/february-2024-poll/-pdf/slu-poll-february-2024-crosstab-results.pdf",
    "-pdf/slu-poll-august-2024-crosstab-results.pdf",
    "-pdf/slu-poll-february-2025-crosstab-results.pdf",
    "-pdf/slu-poll-february-2026-crosstab-results-v2.pdf",
    "-pdf/slu-poll-august-2026-crosstab-results.pdf"))
) |>
  inner_join(waves, by = "wave_name") |>
  select(wave_code, crosstab_url)
stopifnot(nrow(crosstabs) == nrow(waves))
write.csv(crosstabs, "apps/question-search/data/crosstab_links.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
message("Wrote crosstab addresses for ", nrow(crosstabs), " polls")

files <- list.files(gi_dir, pattern = "\\.csv$", full.names = TRUE)
graphs <- bind_rows(lapply(files, function(f) {
  # File names look like "SLU Poll - August 2026 - Generic Graph Information - Draft 11.csv".
  wave_name <- strsplit(basename(f), " - ", fixed = TRUE)[[1]][2]
  # These files are sideways: each row is a setting, each column is a question.
  g <- read.csv(f, header = FALSE, stringsAsFactors = FALSE,
                fileEncoding = "UTF-8-BOM", colClasses = "character")
  row_of <- function(name) trimws(unlist(g[g[[1]] == name, -1], use.names = FALSE))
  data.frame(
    wave_name   = wave_name,
    variable    = row_of("VariableName"),
    graph_title = trimws(paste(row_of("MainTitle_RowOne"), row_of("MainTitle_RowTwo")))
  )
})) |>
  filter(variable != "") |>
  inner_join(waves, by = "wave_name") |>
  select(wave_code, variable, graph_title) |>
  drop_held_back()

in_catalog <- paste(graphs$wave_code, graphs$variable) %in%
  paste(catalog$wave_code, catalog$variable)
message(sum(in_catalog), " of ", nrow(graphs), " graphed questions match the question catalog.")
if (any(!in_catalog)) print(graphs[!in_catalog, c("wave_code", "variable", "graph_title")], row.names = FALSE)

stopifnot(
  length(files) == 11,
  n_distinct(graphs$wave_code) == 11,
  !any(duplicated(graphs[c("wave_code", "variable")]))
)
write.csv(graphs[in_catalog, ], out_path, row.names = FALSE, fileEncoding = "UTF-8")
message("Wrote ", sum(in_catalog), " rows to ", out_path)
