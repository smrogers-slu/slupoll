# copy_topics_data.R: puts the Topics tab's data into the app.
#
# Run from the repo root:  Rscript data-raw/topics/copy_topics_data.R
#
# Reads (from Steve's "Dashboard Planning" folder; set SOURCE_DIR below):
#   navigation/categories-and-topics.csv   the Category and Topic menus
#   navigation/buttons.csv                 the question buttons, one row per place shown
#   navigation/button-questions.csv        which question ids each button opens
#   navigation/related-rating-links.csv    issue ratings and approvals linked from a category
#   results/question-results.csv           every reported question by poll, group and answer
#   directory/question-directory.csv       question wording and details
# Writes (into apps/question-search/data/):
#   the first five files, copied byte for byte, and
#   question-directory.csv, a slim copy: six columns, and only the questions a
#   button or a related-rating link uses.
# Never writes: any of the 16 held-back August 2026 partner questions, or any
# question whose directory status is not "reported" (the script stops instead).
#
# Each input is checked against the md5 it had when the Topics tab was built
# (rebuilt December 10, 2026, about 12:15 PM). When Steve sends new files, update EXPECTED_MD5 from
# his notes; a mismatch stops the script so nothing changes by accident.

# ---- Settings ---------------------------------------------------------------

# Where Steve's files are. The default is the path from this repo (when it sits
# in Dashboard Planning/app-local/slupoll) to Dashboard Planning. On another
# computer, set the folder that holds navigation/, results/ and directory/.
SOURCE_DIR <- Sys.getenv("SLUPOLL_PLANNING_DIR", "../..")
APP_DATA   <- "apps/question-search/data"

EXPECTED_MD5 <- c(
  "navigation/categories-and-topics.csv" = "4df5b359256e1957867d93479ef42362",
  "navigation/buttons.csv"               = "dc54afe4d2f2695fdd6f7efbb43e9b29",
  "navigation/button-questions.csv"      = "e935526afbb7dcf6239f37339165eb7b",
  "navigation/related-rating-links.csv"  = "090b9cc6a69da0b1b544dd05d3db776c",
  "results/question-results.csv"         = "2f071f76d0276135e58f7ba352d6b1c7",
  "directory/question-directory.csv"     = "b8ef5f3fa15ad25f42e6213adc9871bb"
)

# August 2026 partner questions that must never be public (D18, Fable F1).
HELD_BACK <- c("ENG001", paste0("ENG002_m_", 1:5), sprintf("ENG%03d", 3:12))

DIRECTORY_COLUMNS <- c("id", "poll", "poll_abbrev", "display_wording", "answer_options", "unit")

# ---- Checks on the inputs ---------------------------------------------------

if (!dir.exists(APP_DATA)) stop("Run this from the repo root (", APP_DATA, " not found).")
paths <- file.path(SOURCE_DIR, names(EXPECTED_MD5))
missing <- paths[!file.exists(paths)]
if (length(missing)) stop("Not found: ", paste(missing, collapse = ", "),
                          "\nSet SLUPOLL_PLANNING_DIR to the Dashboard Planning folder.")
got <- unname(tools::md5sum(paths))
bad <- names(EXPECTED_MD5)[got != EXPECTED_MD5]
if (length(bad)) stop("md5 differs from the expected value for: ", paste(bad, collapse = ", "))
cat("All six inputs match their expected md5.\n")

held_ids <- function(ids) {
  # an id is "<poll>_<question>", for example AUG26_ENG003
  sub("^[A-Z]{3}[0-9]{2}_", "", ids) %in% HELD_BACK
}

# ---- Copy the five files unchanged --------------------------------------------

rd <- function(p) read.csv(file.path(SOURCE_DIR, p), stringsAsFactors = FALSE,
                           colClasses = "character", na.strings = "", encoding = "UTF-8")
bq <- rd("navigation/button-questions.csv")
rl <- rd("navigation/related-rating-links.csv")
res_ids <- unique(rd("results/question-results.csv")$id)
for (chk in list(list("button-questions.csv", bq$id), list("related-rating-links.csv", rl$id),
                 list("question-results.csv", res_ids))) {
  if (any(held_ids(chk[[2]]))) stop(chk[[1]], " holds a held-back id; nothing written.")
}

copied <- c("navigation/categories-and-topics.csv", "navigation/buttons.csv",
            "navigation/button-questions.csv", "navigation/related-rating-links.csv",
            "results/question-results.csv")

# ---- The slim directory -------------------------------------------------------

d <- rd("directory/question-directory.csv")
need <- unique(c(bq$id, rl$id))
slim <- d[d$id %in% need, ]
if (length(setdiff(need, slim$id))) stop("Not in the directory: ",
                                        paste(setdiff(need, slim$id), collapse = ", "))
if (any(held_ids(slim$id))) stop("A held-back id would be written; nothing written.")
not_reported <- slim$id[slim$status != "reported"]
if (length(not_reported)) stop("Not reported in the directory: ", paste(not_reported, collapse = ", "))
slim <- slim[order(match(slim$id, d$id)), DIRECTORY_COLUMNS]

# ---- Write --------------------------------------------------------------------

for (p in copied) {
  ok <- file.copy(file.path(SOURCE_DIR, p), file.path(APP_DATA, basename(p)), overwrite = TRUE)
  if (!ok) stop("Could not copy ", p)
}
write.csv(slim, file.path(APP_DATA, "question-directory.csv"), row.names = FALSE,
          na = "", fileEncoding = "UTF-8")

out <- file.path(APP_DATA, c(basename(copied), "question-directory.csv"))
cat("\nWritten (rows, md5):\n")
for (f in out) {
  n <- nrow(read.csv(f, colClasses = "character", encoding = "UTF-8"))
  cat(sprintf("  %-28s %7d  %s\n", basename(f), n, tools::md5sum(f)))
}
same <- unname(tools::md5sum(file.path(APP_DATA, basename(copied)))) ==
        unname(tools::md5sum(file.path(SOURCE_DIR, copied)))
cat(if (all(same)) "The five copied files are byte-identical to the inputs.\n"
    else "WARNING: a copied file differs from its input.\n")
