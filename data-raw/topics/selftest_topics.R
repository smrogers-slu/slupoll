# selftest_topics.R: checks the Questions by Topic and Questions by Poll tabs
# without a browser.
#
# Run from the repo root:  Rscript data-raw/topics/selftest_topics.R
# Questions by Topic: builds the page for every button, for all voters and
# for every group set the button has rows for (each view and each "Answer to
# show" choice), draws its plotly charts, and builds its wording box, notes
# and table. Questions by Poll: the same for every poll and button pair (all
# voters and every set; charts for all voters). Prints PASS or FAIL with
# counts. Writes nothing.

app_dir <- "apps/question-search"
if (!dir.exists(app_dir)) stop("Run this from the repo root.")
t0 <- Sys.time()
old <- setwd(app_dir)
suppressPackageStartupMessages({
  source("R/issue_trends.R", local = FALSE)
  source("R/topics.R", local = FALSE)
})

results <- list()
check <- function(name, ok, count = "", detail = "") results[[length(results) + 1]] <<-
  data.frame(check = name, result = if (isTRUE(ok)) "PASS" else "FAIL", count = as.character(count),
             detail = paste(head(detail, 4), collapse = "; "))

# ---- 1. The data read ----------------------------------------------------------------
hdr <- names(read.csv("data/question-results.csv", nrows = 1))
check("categories-and-topics.csv: 83 rows", nrow(tp_cats) == 83, nrow(tp_cats))
check("buttons.csv: 500 rows, 19 columns, 382 buttons",
      nrow(tp_buttons) == 500 && ncol(tp_buttons) == 19 && length(unique(tp_buttons$button_key)) == 382,
      sprintf("%d rows, %d columns, %d buttons", nrow(tp_buttons), ncol(tp_buttons), length(unique(tp_buttons$button_key))))
check("button-questions.csv: 547 rows", nrow(tp_members) == 547, nrow(tp_members))
check("related-rating-links.csv: 132 rows", nrow(tp_links) == 132, nrow(tp_links))
check("question-results.csv: 132,006 rows, 22 columns", nrow(tp_results) == 132006 && length(hdr) == 22,
      sprintf("%d rows, %d columns", nrow(tp_results), length(hdr)))
check("differs_from_print dropped on load", !("differs_from_print" %in% names(tp_results)))
expected <- c("categories-and-topics.csv" = "4df5b359256e1957867d93479ef42362",
              "buttons.csv" = "dc54afe4d2f2695fdd6f7efbb43e9b29",
              "button-questions.csv" = "e935526afbb7dcf6239f37339165eb7b",
              "related-rating-links.csv" = "090b9cc6a69da0b1b544dd05d3db776c",
              "question-results.csv" = "2f071f76d0276135e58f7ba352d6b1c7")
got <- tools::md5sum(file.path("data", names(expected)))
check("the five copied files have their expected md5", all(unname(got) == expected), sum(unname(got) == expected))
check("Aiding the Poor and Cost of Living is the first category",
      identical(tp_categories[1], "Aiding the Poor and Cost of Living"), tp_categories[1])
check("every base_note code is one the app translates",
      all(sub("^filter.*$", "filter", trimws(sub(";.*$", "", unique(na.omit(tp_results$base_note))))) %in% names(tp_base_codes)))

# ---- 2. The 16 held-back questions are in no app data file ----------------------------
held <- c("ENG001", paste0("ENG002_m_", 1:5), sprintf("ENG%03d", 3:12))
pat <- paste0("(^|[^A-Za-z0-9])(", paste(held, collapse = "|"), ")([^A-Za-z0-9]|$)")
hits <- character(0)
for (f in list.files("data", full.names = TRUE)) {
  if (any(grepl(pat, readLines(f, warn = FALSE, encoding = "UTF-8")))) hits <- c(hits, basename(f))
}
check("the 16 held-back ids appear in no app data file", length(hits) == 0,
      sprintf("%d files searched", length(list.files("data"))), hits)

# ---- 3. Every page ---------------------------------------------------------------------
src_key <- paste(tp_results$id, tp_results$group_set, tp_results$group, tp_results$row_type,
                 tp_results$answer_order, sep = "|")
src_pct <- setNames(tp_results$pct, src_key)

bad <- new.env()
for (b in c("errors", "empty", "wrong", "sup_drawn", "dfp", "groups_missing", "no_caption", "line_wrong",
            "raw_code", "warned", "no_bold", "stray_bold", "not_newest", "no_table", "held"))
  assign(b, character(0), envir = bad)
flag <- function(b, tag) assign(b, c(get(b, envir = bad), tag), envir = bad)
count <- new.env(); count$pages <- 0; count$charts <- 0; count$gap <- 0; count$poll_pages <- 0
kinds <- character(0); views <- character(0); modes <- character(0)
held_pat <- paste0("\\b(", paste(held, collapse = "|"), ")\\b")

run <- function(spec, set, view, answer = NULL, draw = TRUE) {
  tag <- sprintf("%s%s | %s | %s%s", spec$key, if (spec$single_poll) paste0(" @", spec$poll) else "",
                 set, view %||% "default", if (is.null(answer)) "" else paste(" |", answer))
  w <- character(0)
  pg <- withCallingHandlers(tryCatch({
    pg <- tp_page(spec, set, view, answer)
    text <- paste(as.character(tp_wording(spec, pg$graphed)), paste(pg$notes, collapse = " "),
                  paste(pg$gaps, collapse = " "))
    tab <- as.character(tp_table(spec, set))
    if (!grepl("<table", tab)) flag("no_table", tag)
    text <- paste(text, tab)
    pg$text <- text
    if (draw) for (pn in pg$panels) {
      invisible(htmltools::renderTags(tagList(tp_plot(pn), tp_legend(pn))))
      count$charts <- count$charts + 1
    }
    pg
  }, error = function(e) { flag("errors", paste(tag, conditionMessage(e))); NULL }),
  warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  if (length(w)) flag("warned", paste(tag, w[1]))
  if (is.null(pg)) return(NULL)
  count$pages <- count$pages + 1
  if (spec$single_poll) count$poll_pages <- count$poll_pages + 1
  modes <<- union(modes, pg$mode)
  m <- spec$members
  # Wording caption on stacked pages of different questions; no lines where they are not allowed.
  if ((spec$by_member || (spec$same_scale && pg$mode == "all")) && nrow(m) > 1 &&
      !("The wording differs between these questions." %in% pg$notes)) flag("no_caption", tag)
  if (spec$kind %in% c("contest", "versions") || identical(spec$group_kind, "same topic") || spec$single_poll)
    if (any(vapply(pg$panels, function(pn) pn$chart == "lines", TRUE))) flag("line_wrong", tag)
  # No raw base code, no filter condition, no differs_from_print, no held-back id.
  if (grepl("==|full sample|\\bfilter\\b|differs_from_print|POLS0[0-9]+ ?[<>=!]", pg$text) ||
      any(grepl("^(half|quarter|filter)", c(pg$notes)))) flag("raw_code", tag)
  if (grepl(held_pat, pg$text)) flag("held", tag)
  # Bold answers exactly when only some answers are graphed.
  has_bold <- grepl("Bolded option", pg$text)
  some <- pg$mode == "combined" || (!is.null(pg$answer_choices) && length(pg$answer_choices) > 0 &&
                                    !all(m$numeric))
  if (some && !has_bold) flag("no_bold", tag)
  if (!some && has_bold) flag("stray_bold", tag)
  # Stacked panels of polls or questions: newest first.
  titled <- vapply(pg$panels, function(pn) pn$title %||% "", "")
  if (all(nzchar(titled)) && length(titled) > 1 && all(titled %in% m$label)) {
    fm <- as.Date(m$field_mid[match(titled, m$label)])
    if (is.unsorted(rev(fm))) flag("not_newest", tag)
  }
  d <- pg$rows
  if (length(pg$gaps)) count$gap <- count$gap + 1
  if (set == "All" && (is.null(d) || all(is.na(d$value)))) flag("empty", tag)
  if (set != "All" && is.null(d) && length(pg$gaps) == 0) flag("empty", tag)
  if (!is.null(d)) {
    k <- paste(d$id, d$group_set, d$group, d$row_type, d$answer_order, sep = "|")
    badv <- is.na(match(k, src_key)) | (d$pct != src_pct[k] & !(is.na(d$pct) & is.na(src_pct[k]))) |
            (!d$suppressed & d$value != suppressWarnings(as.numeric(src_pct[k])))
    if (any(badv %in% TRUE)) flag("wrong", tag)
    if (any(d$suppressed & !is.na(d$value)) || any(d$suppressed & d$text != "Not shown")) flag("sup_drawn", tag)
    if ("differs_from_print" %in% names(d)) flag("dfp", tag)
    if (set != "All") for (i in unique(d$id)) {
      want <- unique(tp_results$group[tp_results$id == i & tp_results$group_set == set])
      if (!setequal(want, unique(d$group[d$id == i]))) flag("groups_missing", paste(tag, i))
    }
  }
  pg
}

run_all <- function(spec, draw_sets = TRUE) {
  kinds <<- union(kinds, spec$kind); views <<- union(views, spec$default_view)
  run(spec, "All", NULL)
  if (spec$switch) run(spec, "All", if (spec$default_v == "all") "summary" else "all")
  for (set in spec$sets) {
    pg <- run(spec, set, NULL, draw = draw_sets)
    if (spec$switch) run(spec, set, if (spec$default_v == "all") "summary" else "all", draw = draw_sets)
    if (!is.null(pg) && length(pg$answer_choices) > 1)
      for (a in pg$answer_choices[-1]) run(spec, set, NULL, a, draw = FALSE)
  }
}

keys <- unique(tp_buttons$button_key)
combined_default <- character(0)
for (k in keys) {
  spec <- tryCatch(tp_spec(k), error = function(e) { flag("errors", paste(k, conditionMessage(e))); NULL })
  if (is.null(spec)) next
  if (spec$default_view == "combined" && !(spec$switch && spec$default_v == "summary"))
    combined_default <- c(combined_default, k)
  run_all(spec)
}

# Questions by Poll: every poll and button pair.
pairs <- unique(tp_members[, c("poll_abbrev", "button_key")])
pairs <- pairs[pairs$button_key %in% tp_home_rows$button_key, ]
for (i in seq_len(nrow(pairs))) {
  spec <- tryCatch(tp_spec(pairs$button_key[i], poll = pairs$poll_abbrev[i]),
                   error = function(e) { flag("errors", paste(pairs$button_key[i], pairs$poll_abbrev[i], conditionMessage(e))); NULL })
  if (!is.null(spec)) run_all(spec, draw_sets = FALSE)
}
listed <- sum(vapply(tp_polls$poll_abbrev, function(p)
  sum(tp_home_rows$button_key %in% tp_poll_keys(p)), 0))

# Round 3: for every poll and category, the buttons listed equal the rows of
# buttons.csv (home and listed) in that category whose button has a question
# in that poll, read straight from the two files; radio values are unique.
raw_b  <- read.csv("data/buttons.csv", na.strings = "", stringsAsFactors = FALSE)
raw_bq <- read.csv("data/button-questions.csv", na.strings = "", stringsAsFactors = FALSE)
place_bad <- character(0); place_n <- 0
for (p in unique(raw_bq$poll_abbrev)) {
  pkeys <- unique(raw_bq$button_key[raw_bq$poll_abbrev == p])
  want <- raw_b[raw_b$button_key %in% pkeys, ]
  want_cats <- unique(want$category[order(want$category_order)])
  got_cats <- tryCatch(tp_poll_categories(p), error = function(e) character(0))
  if (!identical(want_cats, got_cats)) place_bad <- c(place_bad, paste(p, "categories"))
  for (cat in want_cats) {
    w <- want[want$category == cat, ]
    g <- tryCatch(tp_poll_place(p, cat), error = function(e) NULL)
    place_n <- place_n + 1
    if (is.null(g) || !setequal(paste(w$topic, w$button_key), paste(g$topic, g$button_key)) ||
        nrow(w) != nrow(g) || anyDuplicated(g$value) ||
        !all(tp_value_key(g$value) == g$button_key))
      place_bad <- c(place_bad, paste(p, cat))
  }
}

# The interface builds, and no page text names differs_from_print.
ui_ok <- tryCatch({ html <- paste(as.character(topics_ui("topics")), as.character(polls_ui("polls")))
                    !grepl("differs_from_print", html) }, error = function(e) FALSE)
g <- function(b) get(b, envir = bad)

check("no errors building any page, chart or table", length(g("errors")) == 0, length(g("errors")), g("errors"))
check("no warnings from any page or chart (bargroupgap)", length(g("warned")) == 0, length(g("warned")), g("warned"))
check("every page has at least one row (all voters: a shown value)", length(g("empty")) == 0, length(g("empty")), g("empty"))
check("every value drawn equals the results file pct", length(g("wrong")) == 0, length(g("wrong")), g("wrong"))
check("no suppressed value drawn (shown as 'Not shown')", length(g("sup_drawn")) == 0, length(g("sup_drawn")), g("sup_drawn"))
check("every group of the chosen set is drawn", length(g("groups_missing")) == 0, length(g("groups_missing")), g("groups_missing"))
check("the results table builds for every page", length(g("no_table")) == 0, length(g("no_table")), g("no_table"))
check("no raw base code or filter condition in any page text", length(g("raw_code")) == 0, length(g("raw_code")), g("raw_code"))
check("differs_from_print appears nowhere", length(g("dfp")) == 0 && ui_ok, length(g("dfp")))
check("the 16 held-back ids appear in no page text", length(g("held")) == 0, length(g("held")), g("held"))
check("same-topic and versions pages carry the wording caption", length(g("no_caption")) == 0, length(g("no_caption")), g("no_caption"))
check("contests, versions, same-topic and one-poll pages never draw a line", length(g("line_wrong")) == 0, length(g("line_wrong")), g("line_wrong"))
check("graphed answers are bold when only some are graphed", length(g("no_bold")) == 0, length(g("no_bold")), g("no_bold"))
check("no bold answers when every answer is graphed", length(g("stray_bold")) == 0, length(g("stray_bold")), g("stray_bold"))
check("stacked panels run newest first", length(g("not_newest")) == 0, length(g("not_newest")), g("not_newest"))
check("the 3 combined-default buttons open on the combined figure", length(combined_default) == 0 &&
      sum(tp_home_rows$default_view == "combined") == 3, length(combined_default), combined_default)
six <- c("single", "battery", "exact series", "related group", "contest", "versions")
check("every button kind exercised", all(six %in% kinds), length(intersect(six, kinds)), paste(kinds, collapse = ", "))
check("every default_view exercised (combined, every answer, median)",
      all(c("combined", "every answer", "median") %in% views), paste(views, collapse = ", "))
check("all 382 buttons built on Questions by Topic", length(keys) == 382, length(keys))
check("every poll and button pair built on Questions by Poll", count$poll_pages > 0 && listed == nrow(pairs),
      sprintf("%d pairs, %d listed", nrow(pairs), listed))
check("Questions by Poll lists each category's home and listed buttons for its poll",
      length(place_bad) == 0 && place_n > 0,
      sprintf("%d poll and category lists", place_n), head(place_bad, 4))
s24 <- tp_poll_place("AUG24", "Sports, Gambling, and Video Lotteries")$button_key
s24f <- tp_poll_place("FEB24", "Sports, Gambling, and Video Lotteries")$button_key
check("August 2024 Sports lists 6 buttons, February 2024 lists 3",
      length(s24) == 6 && all(c("AUG24_POLS036", "AUG24_POLS047", "AUG24_POLS048") %in% s24) &&
        length(s24f) == 3, sprintf("%d and %d", length(s24), length(s24f)))
rk <- unique(tp_links$series_key[!is.na(tp_links$series_key)])
matched <- rk[!is.na(vapply(rk, tp_rating_target, ""))]
check("related ratings: 5 series link to Issue Ratings", length(matched) == 5, length(matched), matched)

res <- do.call(rbind, results)
cat("\nQuestions by Topic and Questions by Poll self-test\n")
for (i in seq_len(nrow(res))) cat(sprintf("%-4s %-70s %s %s\n", res$result[i], res$check[i], res$count[i],
                                          if (nzchar(res$detail[i])) paste0("[", res$detail[i], "]") else ""))
cat(sprintf("\nPages built: %d (%d on Questions by Poll); charts drawn: %d; page modes seen: %s.\n",
            count$pages, count$poll_pages, count$charts, paste(modes, collapse = ", ")))
cat(sprintf("Pages with an expected gap (a poll with no rows for the chosen set, or without the chosen answer): %d.\n",
            count$gap))
cat(sprintf("Related ratings linked: %s.\n", paste(matched, collapse = ", ")))
cat(sprintf("Failures: %d.  Time: %.0f seconds.\n", sum(res$result == "FAIL"),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
setwd(old)
