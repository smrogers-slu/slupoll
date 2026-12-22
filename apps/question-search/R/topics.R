# Questions by Topic and Questions by Poll: every reported question, drawn from
# Steve's navigation and results files (DECISIONS D16, D17, D33, D34, D36).
# Questions by Topic takes the place of the Policy Trends tab.
#
#   Questions by Topic   Category, Topic, Question; a page shows every poll
#   Questions by Poll    Poll, Category, Question; a page shows that poll only
#
# Both tabs build their pages with the same code (tp_spec, tp_page, tp_plot,
# tp_table and the shared right-hand card, tp_graph_card and tp_page_server).
#
# Shiny loads every file in R/ before app.R, in alphabetical order, so this
# file runs after issue_trends.R and reuses its helpers and colors by name:
# answer_colors, not_sure_gray, color_for, ordered_colors, link_icon,
# list_and, view_choices, min_polls_for_lines, max_all_labels, poll_dates,
# trend_questions.
#
# Data (in data/, copied in by data-raw/topics/copy_topics_data.R; never edit
# by hand):
#   categories-and-topics.csv  the Category and Topic menus, in order
#   buttons.csv                one row per place a question button shows:
#                              its short description, kind and default view
#   button-questions.csv       which question ids each button opens
#   related-rating-links.csv   issue ratings and approvals linked from a category
#   question-results.csv       every reported question by poll, group and answer;
#                              rounded once, groups under 31 suppressed
#   question-directory.csv     wording, answer options and unit of each question
#
# Rules: the tabs read percentages as given and compute nothing from
# respondent data (D16). Suppressed rows have no number and show
# "Not shown". The results file's differs_from_print column is dropped on
# load and never shown. A base_note's code ("half", "filter: POLS023 == 2")
# is never printed; it is translated into a sentence (tp_base_sentences).

library(shiny)
library(bslib)
library(dplyr)
library(plotly)

# ---- Data ---------------------------------------------------------------------

tp_read <- function(f, ...) read.csv(file.path("data", f), stringsAsFactors = FALSE,
                                     na.strings = "", encoding = "UTF-8", ...)
tp_cats    <- tp_read("categories-and-topics.csv")
tp_buttons <- tp_read("buttons.csv")
tp_members <- tp_read("button-questions.csv")
tp_links   <- tp_read("related-rating-links.csv")
tp_dir     <- tp_read("question-directory.csv")
tp_results <- tp_read("question-results.csv",
                      colClasses = c(answer_code = "character", pct = "character",
                                     pct_raw = "character", moe = "character",
                                     differs_from_print = "character"))
tp_results$differs_from_print <- NULL   # for checks only; never shown (Steve, December 9, 2026)
tp_results$pct_raw <- NULL              # unrounded shares are not shown either
tp_results$suppressed <- as.logical(tp_results$suppressed)

tp_by_id       <- split(tp_results, tp_results$id)
tp_numeric_ids <- unique(tp_results$id[tp_results$row_type == "median"])
tp_combined_ids <- unique(tp_results$id[tp_results$row_type == "combined"])
# Two more categories in both Category menus (Aditi, December 18, 2026): they
# are not in Steve's files. Choosing one goes straight to that tab (Aditi,
# December 22, 2026); the menu then goes back to the category shown before.
tp_rating_cats <- c("Issue Ratings", "Approval Ratings")
# Menu order (Aditi, December 22, 2026): Aiding the Poor first, Abortion
# second, then every other category, the two above included, alphabetically.
# Topics within a category are alphabetical. Steve's files are unchanged;
# only the menus are sorted here.
tp_cats_first <- c("Aiding the Poor and Cost of Living", "Abortion")
tp_sort_cats <- function(cats) {
  cats <- unique(cats)
  c(intersect(tp_cats_first, cats), sort(setdiff(cats, tp_cats_first), method = "radix"))
}
tp_alpha <- function(x) order(tolower(x), method = "radix")
tp_categories  <- tp_sort_cats(c(tp_cats$category, tp_rating_cats))
tp_home_rows   <- tp_buttons[tp_buttons$placement == "home", ]

# The polls, newest first (for the Questions by Poll tab).
tp_polls <- unique(tp_members[, c("poll_abbrev", "poll")])
tp_polls$field_mid <- poll_dates$field_mid[match(tp_polls$poll, poll_dates$wave_name)]
tp_polls <- tp_polls[order(tp_polls$field_mid, decreasing = TRUE), ]

# Group sets in the order the Filter by menu lists them (D34: all 13).
tp_group_sets <- c("Party", "Gender", "Age", "Race", "Income", "Education", "Community type",
                   "Region", "Ideology", "Kids in school", "Children under 18",
                   "Physical health", "Mental health")
# Groups side by side: her four answer colors, then three more from her
# ordered_colors palette; never red, orange or gray for a real group (D34).
tp_group_colors <- c(answer_colors, "#8FB3DD", "#B39977", "#4F86C6")
tp_not_shown <- "Not shown: fewer than 31 respondents"

tp_topics_of <- function(cat) {
  x <- tp_cats[tp_cats$category == cat & !is.na(tp_cats$topic), ]
  x$topic[tp_alpha(x$topic)]
}
tp_place <- function(cat, topic) {
  x <- tp_buttons[tp_buttons$category == cat &
                    (if (is.na(topic)) is.na(tp_buttons$topic) else tp_buttons$topic %in% topic), ]
  x[order(x$button_order), ]
}
tp_home <- function(key) tp_home_rows[tp_home_rows$button_key == key, ]

# Questions by Poll: the buttons with a question in a poll, in every category
# where buttons.csv places them, home or listed, as on Questions by Topic
# (Steve, round 3). Order: topic, then button order; the topic name is the
# subheading (a category with no topics keeps the buttons' own subheadings).
# A button in two topics of one category is listed under each, so each radio
# gets its own value: the button key, then "~2", "~3" for later rows.
tp_poll_keys <- function(poll) unique(tp_members$button_key[tp_members$poll_abbrev == poll])
tp_poll_categories <- function(poll) {
  x <- tp_buttons[tp_buttons$button_key %in% tp_poll_keys(poll), ]
  r <- tp_rating_cats[vapply(tp_rating_cats, function(cc) nrow(tp_rating_list(cc, poll)) > 0, TRUE)]
  tp_sort_cats(c(x$category, r))
}
# The questions of a ratings tab, in the tab's own order (for Approval
# Ratings: current officeholders, then past). With a poll, only those asked
# in it (poll is a poll abbreviation, for example FEB26).
tp_rating_list <- function(cat, poll = NULL) {
  q <- trend_questions[trend_questions$issue_group == cat, ]
  q <- q[order(match(q$issue, unique(q$issue)), q$question_order), ]
  if (!is.null(poll)) {
    wave <- tp_polls$poll[match(poll, tp_polls$poll_abbrev)]
    asked <- trend_polls$series_id[trend_polls$wave_name == wave & trend_polls$issue %in% q$issue]
    q <- q[q$series_id %in% asked, ]
  }
  q
}
tp_poll_place <- function(poll, cat) {
  x <- tp_buttons[tp_buttons$button_key %in% tp_poll_keys(poll) & tp_buttons$category == cat, ]
  x <- x[order(!is.na(x$topic), tolower(x$topic), x$button_order, method = "radix"), ]
  if (any(!is.na(x$topic))) x$subheading <- x$topic
  n <- ave(seq_len(nrow(x)), x$button_key, FUN = seq_along)
  x$value <- ifelse(n == 1, x$button_key, paste0(x$button_key, "~", n))
  x
}
tp_value_key <- function(value) sub("~[0-9]+$", "", value)

# ---- Formatting -----------------------------------------------------------------

tp_commas <- function(s) {
  vapply(strsplit(s, ".", fixed = TRUE), function(p) {
    int <- formatC(as.numeric(p[1]), format = "f", digits = 0, big.mark = ",")
    if (length(p) > 1) paste0(int, ".", p[2]) else int
  }, "")
}
tp_clock <- function(m) {
  m <- round(as.numeric(m)); h24 <- (m %/% 60) %% 24
  sprintf("%d:%02d %s", ifelse(h24 %% 12 == 0, 12, h24 %% 12), m %% 60, ifelse(h24 < 12, "AM", "PM"))
}
# A number as text, from the pct column exactly as given.
tp_value_text <- function(pct, unit, row_type, suppressed) {
  out <- character(length(pct))
  for (i in seq_along(pct)) {
    if (isTRUE(suppressed[i]) || is.na(pct[i])) { out[i] <- "Not shown"; next }
    u <- if (is.na(unit[i])) "" else unit[i]
    out[i] <- if (!row_type[i] %in% c("median", "mean")) paste0(pct[i], "%") else switch(u,
      "dollars"                = paste0("$", tp_commas(pct[i])),
      "dollars per hour"       = paste0("$", tp_commas(pct[i]), " per hour"),
      "percent"                = paste0(pct[i], "%"),
      "minutes since midnight" = tp_clock(pct[i]),
      "students"               = paste(tp_commas(pct[i]), "students"),
      "years"                  = paste(tp_commas(pct[i]), "years"),
      tp_commas(pct[i]))
  }
  out
}
# Answers are matched across polls without regard to capital letters or small
# label differences ("Not Sure" and "Not sure"; "Increase" and "Increased").
tp_answer_key <- function(label) sub("d$", "", tolower(gsub("[^A-Za-z0-9]", "", label)))
# Long axis labels wrap onto a second line.
tp_wrap <- function(x, width = 18) vapply(x, function(s)
  paste(strwrap(s, width = width), collapse = "<br>"), "", USE.NAMES = FALSE)

# A results-file base_note as sentences for the public. Its first part (before
# any ";") is a code and is never printed: it is translated, and a filter's
# condition (such as "POLS023 == 2") is dropped. Any text after the first ";"
# is already written for the public and is printed as it is (Steve, D36).
tp_base_codes <- c("full sample" = "",
                   "half"    = "Asked of a random half of the sample.",
                   "quarter" = "Asked of a random quarter of the sample.",
                   "filter"  = "Asked only of the respondents this question applied to.")
tp_base_sentences <- function(note) {
  note <- unique(note[!is.na(note)])
  out <- character(0)
  for (x in note) {
    code <- trimws(sub(";.*$", "", x))
    code <- if (grepl("^filter", code)) "filter" else code
    first <- unname(tp_base_codes[code]); if (is.na(first)) first <- ""
    rest <- if (grepl(";", x, fixed = TRUE)) trimws(sub("^[^;]*;", "", x)) else ""
    out <- c(out, first, rest)
  }
  unique(out[nzchar(out)])
}

# ---- What a button opens ---------------------------------------------------------

# Everything fixed about one button's page. With `poll` (a poll_abbrev), only
# that poll's questions (the Questions by Poll tab).
tp_spec <- function(key, poll = NULL) {
  home <- tp_home(key)
  if (nrow(home) != 1) stop("Unknown button: ", key)
  kind <- home$button_kind
  gkind <- home$group_kind
  m <- tp_members[tp_members$button_key == key, ]
  if (kind == "battery") m <- m[m$id == key, ]     # a select-all question draws its "_all" rows
  m$field_mid <- poll_dates$field_mid[match(m$poll, poll_dates$wave_name)]
  m <- m[order(m$field_mid, m$member_order), ]     # oldest first, as charts over time run
  all_polls <- unique(m$poll_abbrev)
  single_poll <- !is.null(poll)
  if (single_poll) m <- m[m$poll_abbrev == poll, ]
  if (nrow(m) == 0) stop("Button ", key, " has no question in ", poll)
  m$numeric <- m$id %in% tp_numeric_ids
  m$has_combined <- m$id %in% tp_combined_ids
  line <- !single_poll && kind == "exact series" && length(unique(m$poll)) >= min_polls_for_lines
  if (line) {
    # On a line a poll with two members (August 2026 data centers) uses its trend_use = 1 member.
    tu <- vapply(m$id, function(i) tp_by_id[[i]]$trend_use[1], 1L)
    dup <- duplicated(m$poll) | duplicated(m$poll, fromLast = TRUE)
    m <- m[!dup | tu %in% 1L, ]
  }
  # Labels: the poll; a second question in the same poll gets its own label.
  m$label <- m$poll
  dup <- duplicated(m$poll) | duplicated(m$poll, fromLast = TRUE)
  for (i in which(dup)) {
    w <- tp_dir$display_wording[match(m$id[i], tp_dir$id)]
    tag <- regmatches(w, regexpr("\\(asked (first|second)\\)\\s*$", w))
    qid <- sub("^[A-Z]{3}[0-9]{2}_", "", m$id[i])
    m$label[i] <- paste(m$poll[i], if (length(tag)) trimws(tag)
                        else if (kind == "versions") sprintf("(version %s)", sub(".*([a-z])$", "\\1", qid))
                        else sprintf("(%s)", qid))
  }
  sets <- tp_group_sets[tp_group_sets %in% unique(unlist(lapply(m$id, function(i) tp_by_id[[i]]$group_set)))]
  by_member <- kind == "versions" || identical(gkind, "same topic")
  all_numeric <- all(m$numeric)
  # The switch between the combined figure and every answer is offered where
  # every question on the page has a combined row (D36); the page opens on
  # the view buttons.csv names. A page of one poll on the poll tab shows
  # every answer.
  has_switch <- !single_poll && !all_numeric && !by_member && kind != "battery" &&
                all(m$has_combined)
  list(key = key, home = home, kind = kind, group_kind = gkind, poll = poll,
       default_view = home$default_view, members = m, all_polls = all_polls,
       single_poll = single_poll,
       multi_poll = length(unique(m$poll)) > 1,
       same_scale = identical(gkind, "same question, different scale"),
       by_member = by_member, line = line, sets = sets,
       switch = has_switch,
       default_v = if (has_switch && identical(home$default_view, "combined")) "summary" else "all",
       all_numeric = all_numeric)
}

# Row numbers of a page's questions, newest poll first; questions of the same
# poll keep their order (version a before b, asked first before second).
tp_newest <- function(m) order(-as.numeric(as.Date(m$field_mid)), m$member_order)

tp_rows <- function(id, set) {
  r <- tp_by_id[[id]]
  if (is.null(r)) return(tp_results[0, ])
  r[r$group_set == set, , drop = FALSE]
}
# Rows as drawn: one per bar or point.
tp_drawn <- function(r, x, series, member, x_date = as.Date(NA)) {
  if (nrow(r) == 0) return(NULL)
  data.frame(x = x, x_date = x_date, series = series, member = member,
             value = ifelse(r$suppressed, NA_real_, suppressWarnings(as.numeric(r$pct))),
             text = tp_value_text(r$pct, r$unit, r$row_type, r$suppressed),
             suppressed = r$suppressed, n = r$n_unweighted, pct = r$pct, id = r$id,
             group_set = r$group_set, group = r$group, group_order = r$group_order,
             answer = r$answer_label, answer_order = r$answer_order, row_type = r$row_type,
             base_note = r$base_note, unit = r$unit, stringsAsFactors = FALSE)
}
tp_panel <- function(d, x_levels, series_levels, colors, chart, title = NULL)
  list(d = d, x_levels = x_levels, series_levels = series_levels, colors = colors,
       chart = chart, title = title)
# Every answer: her ordered_colors() up to four answers plus Not sure; with more
# answers (where polls asked different scales) the seven group colors, so no two
# answers share a color.
tp_answer_palette <- function(cats) {
  others <- tolower(cats) != "not sure"
  if (sum(others) <= 4) return(ordered_colors(cats))
  out <- rep(not_sure_gray, length(cats))
  out[others] <- tp_group_colors[(seq_len(sum(others)) - 1) %% length(tp_group_colors) + 1]
  setNames(out, cats)
}
tp_group_palette <- function(groups) {
  # Party is navy, brown, light blue (Steve's ruling), so Democrats and
  # Republicans are never the two blues side by side.
  party <- c("Democrats", "Republicans", "Independents")
  if (all(groups %in% party))
    return(setNames(answer_colors[c(1, 3, 2)][match(groups, party)], groups))
  setNames(tp_group_colors[(seq_along(groups) - 1) %% length(tp_group_colors) + 1], groups)
}
tp_groups_in <- function(d) unique(d$group[order(d$group_order)])
tp_key_of <- function(spec, r) if (spec$kind == "contest") as.character(r$answer_order) else tp_answer_key(r$answer_label)

# Answer order when polls worded the answers differently (Aditi, December 22,
# 2026): positive answers first, then neutral, then negative, then Not sure,
# whatever each poll called them. tp_answer_rank() gives a label's place:
# 1 strongly positive, 2 positive, 3 neutral, 4 negative, 5 strongly
# negative, 9 Not sure; NA when the label is none of these (a rating scale,
# a candidate's name), so those keep their own order.
tp_answer_rank <- function(label) {
  l <- tolower(trimws(label))
  strong <- grepl("^(strongly|very|definitely) ", l)
  ns  <- grepl("^(not sure|don.t know|unsure)", l)
  neu <- grepl("^neither", l)
  neg <- grepl("\\b(oppose|disagree|disapprove|against|unfavorable)\\b", l) |
         grepl("^(no|should not|would not|not )", l)
  pos <- grepl("\\b(support|favor|favorable|agree|approve|for)\\b", l) | grepl("^(yes|should|would)\\b", l)
  ifelse(ns, 9, ifelse(neu, 3, ifelse(neg, ifelse(strong, 5, 4), ifelse(pos, ifelse(strong, 1, 2), NA))))
}
# For answer rows from several polls (key, label, poll): when there is more
# than one poll and every answer has a rank, answers of the same rank that no
# poll asked side by side get one key (the first). Returns the keys, the
# ranks and whether this applied (by_kind). Used by the graph and the table.
tp_kind_keys <- function(key, label, poll) {
  rank <- tp_answer_rank(label)
  by_kind <- length(unique(poll)) > 1 && !anyNA(rank)
  if (by_kind) {
    kr <- unique(data.frame(key, rank)); kr <- kr[!duplicated(kr$key), ]
    for (rk in unique(kr$rank)) {
      ks <- kr$key[kr$rank == rk]
      if (length(ks) < 2) next
      if (anyDuplicated(unlist(lapply(ks, function(k) unique(poll[key == k]))))) next
      key[key %in% ks] <- ks[1]
    }
  }
  list(key = key, rank = rank, by_kind = by_kind)
}
# A shared place's name: each poll's own label once, oldest poll first.
tp_joined_label <- function(a) { a <- a[!duplicated(tp_answer_key(a))]; paste(a, collapse = " / ") }

# The view a page shows: "median", "combined" or "all" (every answer).
tp_mode <- function(spec, view = NULL) {
  if (spec$all_numeric) return("median")
  if (spec$switch && identical(view %||% spec$default_v, "summary")) return("combined")
  "all"
}

# Answer choices for "Answer to show" (pages with no combined figure, with a group set).
tp_answer_choices <- function(spec) {
  m <- spec$members
  keyed <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
    r <- tp_rows(m$id[i], "All"); r <- r[r$row_type == "answer", ]
    if (nrow(r) == 0) return(NULL)
    data.frame(k = i, o = r$answer_order, label = r$answer_label, key = tp_key_of(spec, r))
  }))
  if (is.null(keyed)) return(character(0))
  keyed <- keyed[order(keyed$k, keyed$o), ]
  keyed <- keyed[!duplicated(keyed$key), ]
  setNames(keyed$key, keyed$label)
}

# The answer labels a combined row is made of (its answer_code lists the codes, "1+2").
tp_combined_parts <- function(id) {
  r <- tp_rows(id, "All")
  codes <- strsplit(r$answer_code[r$row_type == "combined"][1], "+", fixed = TRUE)[[1]]
  a <- r[r$row_type == "answer", ]
  a$answer_label[a$answer_code %in% codes]
}

# Everything a page shows, for one group set ("All" or a set) and view.
tp_page <- function(spec, set = "All", view = NULL, answer = NULL) {
  m <- spec$members
  mode <- tp_mode(spec, view)
  groups_mode <- set != "All"
  gaps <- character(0); panels <- list(); notes <- character(0); choices <- NULL
  graphed <- NULL    # answers graphed, by question id, when not every answer is

  member_rows <- function(i) {
    r <- tp_rows(m$id[i], set)
    if (nrow(r) == 0) gaps <<- c(gaps, sprintf("No %s groups for %s.", tolower(set), m$label[i]))
    r
  }
  ord <- function(r) r[order(r$group_order, r$answer_order), , drop = FALSE]

  single_poll_panels <- spec$single_poll || spec$by_member ||
                        (spec$kind %in% c("single", "battery") && mode != "combined") ||
                        (spec$same_scale && mode == "all")
  if (single_poll_panels) {
    # One question in one poll per panel, newest first: its answers along the
    # bottom, and all voters (or every group of the set, side by side) as the bars.
    for (i in tp_newest(m)) {
      r <- member_rows(i); if (nrow(r) == 0) next
      r <- ord(if (m$numeric[i]) r[r$row_type == "median", ] else r[r$row_type == "answer", ])
      x <- if (m$numeric[i]) rep(m$label[i], nrow(r)) else r$answer_label
      series <- if (groups_mode) r$group else rep(if (m$numeric[i]) "Median" else "All voters", nrow(r))
      d <- tp_drawn(r, x, series, m$label[i], m$field_mid[i])
      sl <- unique(series)
      panels[[length(panels) + 1]] <- tp_panel(d, unique(x), sl,
        if (groups_mode) tp_group_palette(sl) else setNames(answer_colors[1], sl), "bars",
        title = if (nrow(m) > 1) m$label[i] else NULL)
    }
    if (nrow(m) > 1 && (spec$by_member || spec$same_scale))
      notes <- c(notes, "The wording differs between these questions.")
  } else if (mode %in% c("combined", "median")) {
    # One number per poll: the combined figure (or the median), for all voters
    # or for every group of the set side by side.
    parts <- lapply(seq_len(nrow(m)), function(i) {
      r <- member_rows(i); if (nrow(r) == 0) return(NULL)
      r <- ord(r[r$row_type == (if (m$numeric[i]) "median" else "combined"), ])
      tp_drawn(r, rep(m$label[i], nrow(r)), if (groups_mode) r$group else rep("", nrow(r)),
               m$label[i], m$field_mid[i])
    })
    d <- do.call(rbind, parts)
    if (mode == "combined")
      graphed <- setNames(lapply(m$id, tp_combined_parts), m$id)
    if (!is.null(d)) {
      if (!groups_mode) {
        labs <- unique(d$answer[d$row_type == "combined"])
        d$series <- if (mode == "median") "Median" else
          if (length(unique(tolower(labs))) == 1) labs[1] else "Combined figure"
      }
      sl <- if (groups_mode) tp_groups_in(d) else unique(d$series)
      panels[[1]] <- tp_panel(d, unique(m$label), sl,
        if (groups_mode) tp_group_palette(sl) else color_for(sl), if (spec$line) "lines" else "bars")
    }
  } else if (!groups_mode || spec$switch) {
    # Every answer, one series per answer, polls along the bottom. With a group
    # set (after choosing "Every answer"), one such panel per group.
    all_rows <- lapply(seq_len(nrow(m)), function(i) {
      r <- member_rows(i); if (nrow(r) == 0) return(NULL)
      r <- ord(r[r$row_type == (if (m$numeric[i]) "median" else "answer"), ])
      d <- tp_drawn(r, rep(m$label[i], nrow(r)), tp_key_of(spec, r), m$label[i], m$field_mid[i])
      d$key <- d$series; d
    })
    d <- do.call(rbind, all_rows)
    if (!is.null(d)) {
      # When polls worded an answer differently (Support in one, Favor in
      # another; Aditi, December 22, 2026), answers of the same kind that no
      # poll asked side by side share one place, named "Support / Favor",
      # and every answer goes positive, neutral, negative, Not sure. Only the
      # order and the legend name change; each poll's numbers and its own
      # answer label (in the hover box) are as in question-results.csv.
      # Only when there is more than one poll and every answer is one of
      # these kinds (tp_kind_keys()); any other scale keeps its order.
      by_kind <- FALSE
      if (all(d$row_type == "answer")) {
        kk <- tp_kind_keys(d$key, d$answer, d$member)
        d$key <- kk$key; d$rank <- kk$rank; by_kind <- kk$by_kind
      }
      # The series is named by the first poll's label for that answer, or by
      # every poll's label for a shared place.
      first <- d[order(match(d$member, m$label), d$answer_order), ]
      names_of <- tapply(first$answer, first$key, tp_joined_label)
      first <- first[!duplicated(first$key), ]
      first$answer <- unname(names_of[first$key])
      if (by_kind) first <- first[order(first$rank, seq_len(nrow(first))), ]
      d$hover_name <- d$answer
      d$series <- first$answer[match(d$key, first$key)]
      d$series[d$row_type == "median"] <- "Median"
      sl <- unique(first$answer); if (any(d$row_type == "median")) sl <- unique(c(sl[sl %in% d$series], "Median"))
      sl <- c(sl[tolower(sl) != "not sure"], sl[tolower(sl) == "not sure"])   # Not sure last
      cols <- tp_answer_palette(sl)
      groups <- if (groups_mode) tp_groups_in(d) else "All voters"
      for (g in groups) {
        dg <- if (groups_mode) d[d$group == g, ] else d
        panels[[length(panels) + 1]] <- tp_panel(dg, unique(m$label), sl, cols,
          if (spec$line) "lines" else "bars", title = if (groups_mode) g else NULL)
      }
    }
  } else {
    # No combined figure, with a group set: the answer chosen in "Answer to
    # show", every group of the set side by side.
    choices <- tp_answer_choices(spec)
    if (is.null(answer) || !(answer %in% choices)) answer <- unname(choices[1])
    graphed <- list()
    parts <- lapply(seq_len(nrow(m)), function(i) {
      r <- member_rows(i); if (nrow(r) == 0) return(NULL)
      r <- if (m$numeric[i]) r[r$row_type == "median", ] else
        r[r$row_type == "answer" & tp_key_of(spec, r) == answer, ]
      if (nrow(r) == 0) { gaps <<- c(gaps, sprintf("No \"%s\" answer for %s.", names(choices)[choices == answer], m$label[i])); return(NULL) }
      r <- ord(r)
      if (!m$numeric[i]) graphed[[m$id[i]]] <<- unique(r$answer_label)
      tp_drawn(r, rep(m$label[i], nrow(r)), r$group, m$label[i], m$field_mid[i])
    })
    d <- do.call(rbind, parts)
    if (!is.null(d)) {
      sl <- tp_groups_in(d)
      panels[[1]] <- tp_panel(d, unique(m$label), sl, tp_group_palette(sl), if (spec$line) "lines" else "bars")
    }
  }

  d_all <- do.call(rbind, lapply(panels, `[[`, "d"))
  if (!is.null(d_all) && any(d_all$suppressed)) {
    s <- unique(d_all[d_all$suppressed, c("group", "member")])
    notes <- c(sprintf("%s: %s.", tp_not_shown, list_and(sprintf("%s (%s)", s$group, s$member))), notes)
  }
  # Who was asked, from each question's base_note for the chosen set (translated).
  # A sentence that holds for some polls only names them, newest first.
  bn <- lapply(tp_newest(m), function(i) tp_base_sentences(tp_rows(m$id[i], set)$base_note))
  labs <- m$label[tp_newest(m)]
  for (sen in unique(unlist(bn))) {
    has <- vapply(bn, function(x) sen %in% x, TRUE)
    notes <- c(notes, if (all(has)) sen else paste0(list_and(labs[has]), ": ", sen))
  }
  if (spec$multi_poll && !single_poll_panels && length(panels) && panels[[1]]$chart == "bars")
    notes <- c(notes, "Polls are in time order; the space between them does not show the time between polls.")
  list(spec = spec, set = set, mode = mode, panels = panels, rows = d_all,
       notes = unique(notes), gaps = unique(gaps), answer_choices = choices, answer = answer,
       graphed = graphed)
}

# ---- Drawing (her chart code, adapted) ---------------------------------------------

# A y axis in the question's unit, for medians (D33). Clock times use a window
# around the answers (a whole hour before and after), not midnight.
tp_unit_axis <- function(d) {
  u <- unique(d$unit[!is.na(d$unit)]); u <- if (length(u)) u[1] else ""
  v <- d$value[!is.na(d$value)]
  base <- list(gridcolor = "#e6e6e6", zeroline = FALSE, fixedrange = TRUE, title = "")
  if (u == "minutes since midnight") {
    lo <- if (length(v)) floor((min(v) - 30) / 60) * 60 else 360
    hi <- if (length(v)) ceiling((max(v) + 30) / 60) * 60 else 600
    ticks <- seq(lo, hi, by = 60)
    return(c(base, list(range = c(lo, hi), tickvals = ticks, ticktext = tp_clock(ticks))))
  }
  hi <- if (length(v)) max(v) * 1.18 else 1
  c(base, list(range = c(0, hi), tickprefix = if (u %in% c("dollars", "dollars per hour")) "$" else "",
               ticksuffix = if (u == "percent") "%" else ""))
}

tp_plot <- function(pn, height = 380) {
  d <- pn$d
  numeric_page <- all(d$row_type %in% c("median", "mean"))
  yaxis <- if (numeric_page) tp_unit_axis(d) else
    list(range = c(-2, 104), tickvals = c(0, 25, 50, 75, 100), ticksuffix = "%",
         gridcolor = "#e6e6e6", zeroline = FALSE, fixedrange = TRUE, title = "")
  y_floor <- max(0, yaxis$range[1])
  # A shared answer place ("Support / Favor") shows each poll's own label.
  hover_for <- function(ds) paste0("<b>", if (!is.null(ds$hover_name)) ifelse(is.na(ds$hover_name), ds$series, ds$hover_name) else ds$series,
                                   "</b><br>", ds$x, "<br>",
                                   ifelse(ds$suppressed, tp_not_shown, ds$text),
                                   ifelse(is.na(ds$n), "", paste0("<br>", format(ds$n, big.mark = ","), " asked")))
  # Copied from base_layout() in issue_trends_server() (R/issue_trends.R); the
  # y axis is passed in so medians can use their own unit.
  base_layout <- function(p, ...) {
    layout(p,
      font = list(family = "Archivo Narrow, Arial Narrow, Arial, sans-serif", size = 13),
      margin = list(l = 44, r = 40, t = 10, b = 36),
      hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#C8C9C7",
                        font = list(color = "#1a1a1a", size = 13)),
      yaxis = yaxis,
      ...) |>
      config(displayModeBar = FALSE, responsive = TRUE)
  }

  if (pn$chart == "bars") {
    # Copied from the "bars" branch of output$plot in issue_trends_server(): grouped
    # bars, one trace per series. A suppressed bar keeps its place with "Not shown".
    xl <- tp_wrap(pn$x_levels)
    p <- plot_ly(height = height)
    for (s in pn$series_levels) {
      ds <- d[d$series == s, ]
      ds <- ds[match(pn$x_levels, ds$x), ]
      ds$series <- s; ds$x <- pn$x_levels
      y <- ifelse(is.na(ds$value), ifelse(ds$suppressed %in% TRUE, y_floor, NA), ds$value)
      txt <- ifelse(is.na(ds$text), "", ds$text)
      # A poll with no row for this series (a group set not asked then) has no
      # bar; it is left out, so plotly does not warn. The x axis order is fixed.
      k <- !is.na(y)
      if (!any(k)) next
      p <- add_trace(p, x = xl[k], y = y[k], type = "bar", name = s, showlegend = FALSE,
                     marker = list(color = pn$colors[[s]]),
                     text = txt[k], textposition = "outside",
                     cliponaxis = FALSE, textfont = list(size = 13, color = "#1a1a1a"),
                     hovertext = hover_for(ds)[k], hoverinfo = "text")
    }
    b <- plotly_build(base_layout(p, barmode = "group", bargap = 0.35,
                       hovermode = "closest",
                       xaxis = list(type = "category", categoryorder = "array", categoryarray = xl,
                                    fixedrange = TRUE, title = "", tickfont = list(size = 13))))
    # bargroupgap (her 0.08) is a valid plotly.js layout setting, but plotly for
    # R's checker does not list it and prints a warning. It is set after the
    # build, and the widget is not built (and checked) a second time.
    b$x$layout$bargroupgap <- 0.08
    # Larger labels that grow with the graph's width (scale_bar_fonts() in
    # R/issue_trends.R); the axes make their own margins.
    b$x$layout$xaxis$automargin <- FALSE   # slupollScaleBarFonts() sets it
    b$x$layout$yaxis$automargin <- TRUE
    # The height is the widget's, not the layout's, so it can grow with the labels.
    b$x$layout$height <- NULL; b$height <- height
    b$preRenderHook <- NULL
    return(scale_bar_fonts(b))
  }

  # Copied from the "lines" part of output$plot in issue_trends_server(): a date
  # axis with a small mark for every poll, one line per series.
  p <- plot_ly(height = height)
  p <- add_trace(p, x = poll_dates$field_mid, y = rep(y_floor + 1, nrow(poll_dates)),
                 type = "scatter", mode = "markers", hoverinfo = "skip", showlegend = FALSE,
                 marker = list(symbol = "line-ns-open", size = 8, color = "#b5b6b4",
                               line = list(width = 1.5, color = "#b5b6b4")))
  xs <- unique(d[order(d$x_date), c("x", "x_date")])
  n_polls <- nrow(xs)
  lab <- list()
  for (s in pn$series_levels) {
    ds <- d[d$series == s, ]
    ds <- ds[match(xs$x, ds$x), ]
    ds$series <- s; ds$x <- xs$x
    y <- ds$value
    shown <- which(!is.na(y))
    labelled <- if (n_polls <= max_all_labels) shown else unique(c(shown[1], shown[length(shown)]))
    # Labels are placed as annotations and spread apart where they would
    # overlap (line_label_annotations() in R/issue_trends.R).
    lab[[s]] <- data.frame(x = xs$x_date[labelled], y = y[labelled], text = ds$text[labelled],
                           side = ifelse(n_polls > 1 & labelled == 1, "left", "right"))
    p <- add_trace(p, x = xs$x_date, y = y, type = "scatter", mode = "lines+markers",
                   name = s, showlegend = FALSE, connectgaps = FALSE,
                   line = list(color = pn$colors[[s]], width = 2.5),
                   marker = list(color = pn$colors[[s]], size = 10,
                                 line = list(color = "#ffffff", width = 1.5)),
                   cliponaxis = FALSE,
                   hovertext = hover_for(ds), hoverinfo = "text")
  }
  lab <- do.call(rbind, lab)
  if (is.null(lab)) lab <- data.frame(x = as.Date(character()), y = numeric(), text = character(), side = character())
  lab <- lab[!is.na(lab$y) & !is.na(lab$text), , drop = FALSE]
  p <- layout(p, annotations = line_label_annotations(
    lab$x, lab$y, lab$text, lab$side,
    gap = line_label_gap(yaxis$range, height),
    lo = yaxis$range[1], hi = yaxis$range[2]))
  scale_line_fonts(base_layout(p, hovermode = "closest",
    xaxis = list(type = "date", range = c("2019-07-01", "2027-01-01"),
                 tickmode = "array", tickvals = paste0(2020:2026, "-01-01"),
                 ticktext = as.character(2020:2026), ticklabelmode = "period",
                 showgrid = TRUE, gridcolor = "#eeeeee",
                 zeroline = FALSE, fixedrange = TRUE, title = "")))
}

# Her legend (the trend-legend class): a box for bars, a line for lines.
tp_legend <- function(pn) div(class = "trend-legend",
  lapply(pn$series_levels, function(s) span(tags$i(class = if (pn$chart != "lines") "box",
                                                   style = paste0("background:", pn$colors[[s]])), s)))

# ---- The table under the graph ---------------------------------------------------------
# Like the bottom of her Issue Ratings tab ("Results and margins of error by
# poll"), from the results file as given: a row per poll (newest first), and
# per group of the chosen set; a column per answer, Not sure included; then
# Number asked and MoE (all voters only). Pages whose questions have different
# answers get one small table per question; a battery has a row per option.

tp_moe_text <- function(r) {
  v <- unique(r$moe[!is.na(r$moe)])
  if (length(v)) paste0("±", v[1]) else ""
}
tp_n_text <- function(n) if (length(n) == 0 || is.na(n[1])) "" else format(n[1], big.mark = ",")

tp_one_table <- function(spec, ii, set) {
  m <- spec$members[ii, , drop = FALSE]          # newest first
  th <- function(x, num = FALSE) tags$th(scope = "col", class = if (num) "num", x)
  grp <- set != "All"
  if (spec$kind == "battery") {
    r <- tp_rows(m$id[1], set); r <- r[r$row_type == "answer", ]
    r <- r[order(r$group_order, r$answer_order), ]
    groups <- unique(r$group[order(r$group_order)])
    opts <- unique(r$answer_label[order(r$answer_order)])
    sup <- vapply(groups, function(g) any(r$suppressed[r$group == g]), TRUE)
    cell <- function(o, g) { x <- r[r$answer_label == o & r$group == g, ]
      if (nrow(x) == 0) "" else tp_value_text(x$pct, x$unit, x$row_type, x$suppressed)[1] }
    body <- c(
      lapply(opts, function(o) tags$tr(tags$th(scope = "row", o),
        lapply(groups, function(g) tags$td(class = "num", if (sup[[g]]) "" else cell(o, g))))),
      list(tags$tr(tags$th(scope = "row", "Number asked"),
        lapply(groups, function(g) tags$td(class = "num",
          if (sup[[g]]) tp_not_shown else tp_n_text(r$n_unweighted[r$group == g]))))),
      if (!grp) list(tags$tr(tags$th(scope = "row", "MoE"), tags$td(class = "num", tp_moe_text(r)))))
    return(div(class = "trend-table-wrap", tags$table(class = "trend-table",
      tags$thead(tags$tr(th("Option"), lapply(groups, function(g) th(if (g == "All") "All voters" else g, TRUE)))),
      tags$tbody(body))))
  }
  numeric <- all(m$numeric)
  rows_of <- lapply(seq_len(nrow(m)), function(j) {
    r <- tp_rows(m$id[j], set)
    r[r$row_type == (if (m$numeric[j]) "median" else "answer"), ]
  })
  # Answer columns: matched across polls as on the graph, named by the oldest
  # poll's label, in its order; Not sure last.
  if (!numeric) {
    all_r <- do.call(rbind, lapply(order(as.Date(m$field_mid), m$member_order), function(j) {
      x <- rows_of[[j]]; if (nrow(x) == 0) return(NULL)
      x <- x[order(x$answer_order), ]; x$key <- tp_key_of(spec, x); x }))
    keymap <- NULL
    if (!is.null(all_r)) {
      # Answers worded differently between polls share a column, in the
      # graph's order (tp_kind_keys(); Aditi, December 22, 2026).
      kk <- tp_kind_keys(all_r$key, all_r$answer_label, all_r$id)
      keymap <- setNames(kk$key, all_r$key); keymap <- keymap[!duplicated(names(keymap))]
      all_r$key <- kk$key; all_r$rank <- kk$rank
      names_of <- tapply(all_r$answer_label, all_r$key, tp_joined_label)
      first <- all_r[!duplicated(all_r$key), ]
      if (kk$by_kind) first <- first[order(first$rank, seq_len(nrow(first))), ]
      cols <- data.frame(key = first$key, label = unname(names_of[first$key]))
    } else cols <- data.frame(key = character(0), label = character(0))
    ns_last <- tolower(cols$label) == "not sure"
    cols <- rbind(cols[!ns_last, ], cols[ns_last, ])
  }
  body <- list()
  for (j in seq_len(nrow(m))) {
    r <- rows_of[[j]]
    for (g in unique(r$group[order(r$group_order)])) {
      x <- r[r$group == g, ]
      sup <- any(x$suppressed)
      lead <- list(tags$th(scope = "row", m$label[j]), if (grp) tags$td(g))
      vals <- if (numeric) list(tags$td(class = "num", if (sup) tp_not_shown else
                                  tp_value_text(x$pct, x$unit, x$row_type, x$suppressed)[1]))
              else if (sup) list(tags$td(colspan = nrow(cols), tp_not_shown))
              else { k <- tp_key_of(spec, x); if (!is.null(keymap)) k <- ifelse(k %in% names(keymap), keymap[k], k)
                     lapply(cols$key, function(ck) { y <- x[k == ck, ]
                       tags$td(class = "num", if (nrow(y)) tp_value_text(y$pct, y$unit, y$row_type, y$suppressed)[1] else "") }) }
      tail <- list(tags$td(class = "num", if (sup) "" else tp_n_text(x$n_unweighted)),
                   if (!numeric) tags$td(if (grp) "" else tp_moe_text(tp_rows(m$id[j], "All"))))
      body[[length(body) + 1]] <- tags$tr(lead, vals, tail)
    }
  }
  head <- tags$tr(th("Poll"), if (grp) th(set_display(set)),
                  if (numeric) th("Median", TRUE) else lapply(cols$label, th, num = TRUE),
                  th("Number asked", TRUE), if (!numeric) th("MoE"))
  div(class = "trend-table-wrap", tags$table(class = "trend-table", tags$thead(head), tags$tbody(body)))
}

tp_table <- function(spec, set = "All") {
  m <- spec$members
  newest <- tp_newest(m)
  per_question <- nrow(m) > 1 &&
    (spec$by_member || spec$same_scale || spec$kind == "contest")
  groups_of <- if (per_question) as.list(newest) else list(newest)
  tagList(
    lapply(groups_of, function(ii) tagList(
      if (per_question) h3(class = "trend-h3", paste("Results by poll:", m$label[ii])),
      tp_one_table(spec, ii, set))),
    p(class = "trend-note",
      if (!spec$all_numeric) "All response options are shown, Not sure included; a row may not add up to 100 percent because of rounding.",
      if (!spec$all_numeric) "MoE is the margin of error, in percentage points, for all voters; the poll does not publish margins of error for groups.",
      "Number asked is how many people in the group were asked the question."))
}

# The wording box, in her trend-wording style: newest first. When the graph
# shows only some answers, those answers are bold.
tp_wording <- function(spec, graphed = NULL) {
  m <- spec$members[tp_newest(spec$members), , drop = FALSE]
  w <- tp_dir$display_wording[match(m$id, tp_dir$id)]
  a <- tp_dir$answer_options[match(m$id, tp_dir$id)]
  opts_html <- function(i) {
    if (is.na(a[i])) return(NULL)
    o <- trimws(strsplit(a[i], "|", fixed = TRUE)[[1]])
    bold <- tp_answer_key(o) %in% tp_answer_key(graphed[[m$id[i]]] %||% character(0))
    e <- htmltools::htmlEscape(o)
    HTML(paste(ifelse(bold, paste0("<b>", e, "</b>"), e), collapse = ", "))
  }
  opts <- lapply(seq_len(nrow(m)), opts_html)
  html <- vapply(opts, function(x) paste(as.character(x), collapse = ""), "")
  any_bold <- !is.null(graphed) && any(grepl("<b>", html, fixed = TRUE))
  same_w <- length(unique(tolower(gsub("[^A-Za-z0-9]", "", w)))) == 1
  same_a <- length(unique(tolower(html))) == 1
  label <- paste0("<b>Answer options</b>", if (any_bold) " (Bolded option(s) graphed below)", "<b>:</b>")
  div(class = "trend-wording",
    if (same_w) p(tags$b("Question: "), w[1])
    else tagList(p(tags$b("Question"),
                   if (spec$by_member || spec$same_scale) " (these questions are worded differently):"
                   else if (spec$single_poll) " (each question as it was asked):"
                   else " (the wording changed slightly between polls):"),
                 tags$ul(lapply(seq_along(w), function(i) tags$li(tags$b(paste0(m$label[i], ": ")), w[i])))),
    if (!all(is.na(a))) {
      if (same_a) p(HTML(paste(label, html[1])))
      else tagList(p(HTML(label)),
                   tags$ul(lapply(seq_along(opts), function(i) tags$li(tags$b(paste0(m$label[i], ": ")), opts[[i]]))))
    })
}

# ---- Links ---------------------------------------------------------------------------

# Links: Questions by Topic  .../#topic=<button_key>&by=Party&view=all
#        Questions by Poll   .../#poll=<poll_abbrev>&topic=<button_key>&by=Party
# view is written only when it differs from the page's default ("all" or "combined").
read_topic_link <- function(hash) {
  if (is.null(hash) || !nzchar(hash)) return(NULL)
  parts <- parseQueryString(sub("^#", "", hash))
  key <- parts$topic %||% ""
  if (!is.null(parts$poll) || !nzchar(key) || nrow(tp_home(key)) != 1) return(NULL)
  v <- parts$view %||% ""
  list(key = key, by = parts$by %||% "",
       view = if (v %in% c("combined", "summary")) "summary" else if (v == "all") "all" else NULL)
}
topic_link <- function(key, by = "", view = NULL, default_v = "all") {
  enc <- function(x) URLencode(x, reserved = TRUE)
  paste0("#topic=", enc(key), if (nzchar(by)) paste0("&by=", enc(by)) else "",
         if (!is.null(view) && !identical(view, default_v))
           paste0("&view=", if (view == "summary") "combined" else "all") else "")
}
read_poll_link <- function(hash) {
  if (is.null(hash) || !nzchar(hash)) return(NULL)
  parts <- parseQueryString(sub("^#", "", hash))
  poll <- parts$poll %||% ""
  if (!(poll %in% tp_polls$poll_abbrev)) return(NULL)
  key <- parts$topic %||% ""
  if (!(key %in% tp_poll_keys(poll))) key <- ""
  list(poll = poll, key = key, by = parts$by %||% "")
}
poll_link <- function(poll, key, by = "") {
  enc <- function(x) URLencode(x, reserved = TRUE)
  paste0("#poll=", enc(poll), "&topic=", enc(key), if (nzchar(by)) paste0("&by=", enc(by)) else "")
}

# Related ratings: her Issue Ratings tab holds a question when its series id
# matches ours with hyphens turned to underscores (mo-economy, mo_economy), or
# without a leading "public-" (public-schools-mo, schools_mo; Steve, D36).
tp_rating_ids <- trend_questions$series_id[trend_questions$issue_group == "Issue Ratings"]
tp_rating_target <- function(series_key) {
  s <- c(gsub("-", "_", series_key), gsub("-", "_", sub("^public-", "", series_key)))
  s <- s[s %in% tp_rating_ids]
  if (length(s)) s[1] else NA_character_
}

# Radio buttons with small, unclickable subheadings between groups (D17), in
# the same markup as radioButtons(), so her styles apply.
tp_radio <- function(id, label, items, selected) {
  out <- list(); last <- NA_character_
  for (i in seq_len(nrow(items))) {
    sub <- items$subheading[i]
    if (!is.na(sub) && !identical(sub, last)) out[[length(out) + 1]] <- div(class = "topic-subheading", sub)
    last <- sub
    key <- if (!is.null(items$value)) items$value[i] else items$button_key[i]
    out[[length(out) + 1]] <- div(class = "radio", tags$label(
      tags$input(type = "radio", name = id, value = key, checked = if (identical(key, selected)) NA),
      span(items$short_description[i])))
  }
  div(id = id, class = "form-group shiny-input-radiogroup shiny-input-container", role = "radiogroup",
      style = "width:100%;", `aria-labelledby` = paste0(id, "-label"),
      tags$label(class = "control-label", id = paste0(id, "-label"), `for` = id, label),
      div(class = "shiny-options-group", out))
}

# ---- UI ---------------------------------------------------------------------------------

# Styles for both tabs, and the Reset button beside "Filter by" (her Issue
# Ratings tab uses the filter-row and filter-reset classes too).
tp_css <- "
  .topic-subheading { font-size: .8rem; color: #767676; text-transform: uppercase;
                      letter-spacing: .04em; margin: 10px 0 2px; cursor: default; }
  .topic-panel + .topic-panel { margin-top: 14px; }
  .topic-related ul { padding-left: 18px; margin: 4px 0 0; font-size: .95rem; }
  .topic-across { margin: 0 0 6px; }
  .filter-row { display: flex; align-items: flex-end; gap: 8px; }
  .filter-row .form-group { flex: 1 1 auto; min-width: 0; margin-bottom: 0; }
  .filter-reset { flex: 0 0 auto; margin-bottom: 1px; }
  .trend-controls .trend-hint { margin-top: 10px; }
"

# "Filter by" with its Reset button, and her hint.
tp_filter_row <- function(ns) tagList(
  div(class = "filter-row",
    selectInput(ns("filter_by"), filter_by_label,
                choices = c("No filter (all voters)" = "none", set_choices(tp_group_sets)), width = "100%"),
    actionButton(ns("reset"), "Reset", class = "btn-sm btn-outline-secondary filter-reset",
                 title = "Back to all voters and the page's first view")),
  p(class = "trend-hint",
    "One group set at a time, with all its groups side by side: the poll has about",
    "900 respondents, so groups within groups get too small."))

# The right-hand card, the same on both tabs.
tp_graph_card <- function(ns) card(class = "trend-graph", card_body(
  # Her copy-link icon (from issue_trends_ui()): it copies a link to the
  # current view, leaving out Posit's temporary "/_w_<id>/" part, and shows
  # the link in a box if the browser blocks the clipboard (copy_link_js in
  # R/issue_trends.R; singleton() adds the script to the page only once).
  singleton(tags$head(tags$script(HTML(copy_link_js)))),
  singleton(tags$head(tags$script(HTML(bar_font_js)))),
  singleton(tags$head(tags$script(HTML(line_font_js)))),
  tags$button(type = "button", class = "btn trend-copy",
    title = "Copy a link to this graph", `aria-label` = "Copy a link to this graph",
    onclick = "copyTrendLink(this)",
    HTML(link_icon), span(class = "trend-copied", "Copied")),
  uiOutput(ns("header")),
  conditionalPanel("output.has_switch", ns = ns,
    radioButtons(ns("view"), NULL, inline = TRUE, choices = view_choices, selected = "all")),
  uiOutput(ns("answer_ui")),
  uiOutput(ns("charts")),
  uiOutput(ns("notes")),
  tags$details(class = "trend-details", open = NA,
    tags$summary("Results and margins of error by poll"),
    uiOutput(ns("table")))
))

tp_footer <- tags$footer(class = "app-footer",
  "How these are calculated: percentages are weighted and include everyone who was",
  "asked the question, including people who answered Not sure. Groups follow the poll's",
  "standard definitions. A group's result is not shown when fewer than 31 people in the",
  "group were asked. Numbers come from the poll's results file and are rounded once.")

# Inside a module server: when the Category menu is set to Issue Ratings or
# Approval Ratings, return list(tab, at) (app.R opens that tab, as the user
# left it) and set the menu back to the category shown before.
tp_rating_redirect <- function(input, session) {
  go <- reactiveVal(NULL)
  last_cat <- reactiveVal(NULL)
  observeEvent(input$category, {
    if (input$category %in% tp_rating_cats) {
      go(list(tab = input$category, at = Sys.time()))
      back <- last_cat()
      if (is.null(back)) back <- setdiff(tp_categories, tp_rating_cats)[1]
      updateSelectInput(session, "category", selected = back)
    } else last_cat(input$category)
  })
  go
}

topics_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$style(HTML(tp_css)),
    p(class = "intro",
      "Choose a category, a topic and a question. Filter by a group set if you like:",
      "every group in the set is shown side by side.",
      "On line graphs, dots sit at the middle of the dates each poll was in the field, so the",
      "gaps between dots show the real time between polls. Hover over or tap a bar or dot for the details."),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(4, 8)),
      card(class = "trend-controls", card_body(
        selectInput(ns("category"), "Category", choices = tp_categories, width = "100%"),
        conditionalPanel("output.has_topics", ns = ns,
          selectInput(ns("topic"), "Topic", choices = tp_topics_of(tp_categories[1]), width = "100%")),
        uiOutput(ns("related")),
        uiOutput(ns("buttons")),
        tags$hr(),
        tp_filter_row(ns)
      )),
      tp_graph_card(ns)
    ),
    tp_footer
  )
}

polls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    p(class = "intro",
      "Choose a poll, a category and a question to see that poll's results. Filter by a",
      "group set if you like: every group in the set is shown side by side.",
      "Hover over or tap a bar for the details."),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(4, 8)),
      card(class = "trend-controls", card_body(
        selectInput(ns("poll"), "Poll", width = "100%",
                    choices = setNames(tp_polls$poll_abbrev, tp_polls$poll)),
        selectInput(ns("category"), "Category", width = "100%",
                    choices = tp_poll_categories(tp_polls$poll_abbrev[1])),
        uiOutput(ns("buttons")),
        tags$hr(),
        tp_filter_row(ns)
      )),
      tp_graph_card(ns)
    ),
    tp_footer
  )
}

# ---- Server: the shared right-hand card ------------------------------------------------------

# Called inside a module server. `spec` is a reactive tp_spec(); `pending`
# holds a link's group set and view until the link's own question is showing.
tp_page_server <- function(input, output, session, spec, pending) {
  last_sig <- reactiveVal("")

  # A new question offers the group sets it has; the chosen set stays when it can.
  observeEvent(spec(), {
    s <- spec()
    if (!is.null(pending$for_key) && !identical(s$key, pending$for_key)) return()
    sig <- paste(s$key, s$poll %||% "")
    if (identical(sig, isolate(last_sig()))) return()      # the same page again
    last_sig(sig)
    pending$for_key <- NULL
    want <- if (!is.null(pending$by)) pending$by else isolate(input$filter_by)
    pending$by <- NULL
    sel <- if (!is.null(want) && want %in% s$sets) want else "none"
    updateSelectInput(session, "filter_by", choices = c("No filter (all voters)" = "none", set_choices(s$sets)),
                      selected = sel)
    v <- if (!is.null(pending$view) && pending$view %in% view_choices) pending$view else s$default_v
    pending$view <- NULL
    updateRadioButtons(session, "view", selected = v)
  })
  # Reset: all voters and the page's first view.
  observeEvent(input$reset, {
    updateSelectInput(session, "filter_by", selected = "none")
    updateRadioButtons(session, "view", selected = spec()$default_v)
  })

  cur_set <- reactive({
    s <- spec(); f <- input$filter_by
    if (is.null(f) || identical(f, "none") || !(f %in% s$sets)) "All" else f
  })
  output$has_switch <- reactive(spec()$switch)
  outputOptions(output, "has_switch", suspendWhenHidden = FALSE)

  page <- reactive(tp_page(spec(), cur_set(), input$view, input$answer))

  output$answer_ui <- renderUI({
    pg <- page()
    if (is.null(pg$answer_choices) || length(pg$answer_choices) < 2) return(NULL)
    selectInput(session$ns("answer"), "Answer to show", choices = pg$answer_choices,
                selected = pg$answer, width = "auto")
  })

  output$header <- renderUI({
    pg <- page(); s <- pg$spec
    waves <- unique(s$members$poll[tp_newest(s$members)])   # newest first
    asked <- if (s$single_poll) paste("Poll:", waves)
             else if (length(waves) == 1) paste("Asked in 1 poll:", waves)
             else if (length(waves) <= 4) sprintf("Asked in %d polls: %s", length(waves), list_and(waves))
             else sprintf("Asked in %d polls, %s back to %s", length(waves), waves[1], waves[length(waves)])
    showing <- if (pg$set == "All") "All voters" else {
      g <- if (is.null(pg$rows)) character(0) else tp_groups_in(pg$rows)
      # Community type: "Urban, Suburban and Rural" says it all.
      if (pg$set == "Community type") list_and(g) else sprintf("%s (%s)", pg$set, list_and(g))
    }
    tagList(
      if (s$single_poll && length(s$all_polls) > 1)
        p(class = "topic-across", tags$a(href = "#", "See this question across polls",
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                            session$ns("across"), s$key))),
      h2(class = "trend-title", s$home$short_description),
      p(class = "trend-showing", paste("Showing:", showing)),
      p(class = "trend-asked", asked),
      tp_wording(s, pg$graphed))
  })

  output$charts <- renderUI({
    pg <- page()
    if (length(pg$panels) == 0) return(p(class = "trend-note", "No results to show for this choice."))
    h <- if (length(pg$panels) > 1) 300 else 380
    tagList(lapply(pg$panels, function(pn) div(class = "topic-panel",
      if (!is.null(pn$title)) h3(class = "trend-h3", pn$title),
      tp_legend(pn),
      graph_box(tp_plot(pn, height = h)))))
  })

  output$notes <- renderUI({
    pg <- page()
    tagList(lapply(c(pg$notes, pg$gaps), function(x) p(class = "trend-note", x)))
  })

  output$table <- renderUI(tp_table(spec(), cur_set()))

  list(page = page, cur_set = cur_set)
}

# ---- Server: Questions by Topic ----------------------------------------------------------------

# `open` is a reactive that, when it changes, opens list(key, by) on this tab
# (from "See this question across polls" on the poll tab). Returns a list of
# reactives: rating (an Issue Ratings series id clicked in Related ratings).
topics_server <- function(id, active = reactive(TRUE), open = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    pending <- reactiveValues(key = NULL, by = NULL, view = NULL, for_key = NULL)
    link_read <- reactiveVal(FALSE)

    go_to <- function(key, by, view) {
      h <- tp_home(key)
      pending$key <- key; pending$by <- by; pending$view <- view; pending$for_key <- key
      updateSelectInput(session, "category", selected = h$category)
      if (!is.na(h$topic)) updateSelectInput(session, "topic", choices = tp_topics_of(h$category),
                                             selected = h$topic)
      updateRadioButtons(session, "button", selected = key)
    }

    # ---- Opening a link to a view (#topic=...) ------------------------------------------
    observeEvent(session$clientData$url_hash, {
      link <- read_topic_link(session$clientData$url_hash)
      if (!is.null(link)) go_to(link$key, link$by, link$view)
      link_read(TRUE)
    }, once = TRUE)
    observeEvent(open(), {
      o <- open()
      if (identical(isolate(cur_key()), o$key)) {   # already showing: only the group set changes
        updateSelectInput(session, "filter_by", selected = if (o$by %in% spec()$sets) o$by else "none")
      } else go_to(o$key, o$by, NULL)
    })

    output$has_topics <- reactive(length(tp_topics_of(req(input$category))) > 0)
    outputOptions(output, "has_topics", suspendWhenHidden = FALSE)

    observeEvent(input$category, {
      t <- tp_topics_of(input$category)
      if (length(t)) {
        sel <- if (!is.null(pending$key) && tp_home(pending$key)$category == input$category &&
                   tp_home(pending$key)$topic %in% t) tp_home(pending$key)$topic
               else if (isTRUE(isolate(input$topic) %in% t)) isolate(input$topic) else t[1]
        updateSelectInput(session, "topic", choices = t, selected = sel)
      }
    }, ignoreInit = TRUE)

    cur_topic <- reactive({
      t <- tp_topics_of(req(input$category))
      if (length(t) == 0) return(NA_character_)
      if (!is.null(input$topic) && input$topic %in% t) input$topic else t[1]
    })
    place <- reactive(tp_place(input$category, cur_topic()))

    output$buttons <- renderUI({
      x <- place(); req(nrow(x) > 0)
      keep <- isolate(input$button)
      sel <- if (!is.null(pending$key) && pending$key %in% x$button_key) pending$key
             else if (!is.null(keep) && keep %in% x$button_key) keep else x$button_key[1]
      tp_radio(session$ns("button"), "Question", x, sel)
    })
    cur_key <- reactive({
      x <- place(); req(nrow(x) > 0)
      if (!is.null(input$button) && input$button %in% x$button_key) input$button else x$button_key[1]
    })
    observeEvent(input$button, { if (identical(input$button, pending$key)) pending$key <- NULL })

    spec <- reactive(tp_spec(cur_key()))
    pg <- tp_page_server(input, output, session, spec, pending)

    # ---- Keeping the address bar's link up to date ------------------------------------
    observe({
      req(link_read(), active())
      s <- spec()
      by <- if (pg$cur_set() == "All") "" else pg$cur_set()
      view <- if (s$switch) input$view else NULL
      updateQueryString(topic_link(s$key, by, view, s$default_v), mode = "replace")
    })

    # ---- Related ratings ----------------------------------------------------------------
    output$related <- renderUI({
      x <- tp_links[tp_links$category == req(input$category), ]
      if (nrow(x) == 0) return(NULL)
      x <- x[!duplicated(paste(x$series_key, x$rating)), ]
      items <- lapply(seq_len(nrow(x)), function(i) {
        target <- tp_rating_target(x$series_key[i])
        if (is.na(target)) tags$li(x$rating[i], span(class = "trend-hint", paste0(" (", x$kind[i], ")")))
        else tags$li(tags$a(href = "#", x$rating[i],
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                            session$ns("rating_click"), target)),
          span(class = "trend-hint", " (Issue Ratings tab)"))
      })
      tags$details(class = "trend-details topic-related",
        tags$summary(sprintf("Related ratings (%d)", nrow(x))), tags$ul(items))
    })

    rating_go <- tp_rating_redirect(input, session)
    list(rating = reactive(input$rating_click), rating_go = rating_go)
  })
}

# ---- Server: Questions by Poll -------------------------------------------------------------------

# `open` is a reactive that, when it changes, opens list(poll, key) on this
# tab (from "Full results" on Question Search; Aditi, December 18, 2026).
# Returns a list of reactives: across (list(key, by) when "See this question
# across polls" is clicked; app.R opens it on Questions by Topic).
polls_server <- function(id, active = reactive(TRUE), open = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    pending <- reactiveValues(key = NULL, by = NULL, view = NULL, for_key = NULL)
    link_read <- reactiveVal(FALSE)

    # Open a poll and button at the button's home category, as a link does,
    # back to all voters. When the poll and category are already showing, the
    # list is not drawn again, so the radio button is set directly.
    observeEvent(open(), {
      o <- open()
      # Already showing: only back to all voters.
      cur <- tryCatch(isolate(cur_key()), error = function(e) NULL)
      if (identical(input$poll, o$poll) && identical(cur, o$key)) {
        updateSelectInput(session, "filter_by", selected = "none")
        return()
      }
      cat_home <- tp_home(o$key)$category
      pending$key <- o$key; pending$by <- ""; pending$for_key <- o$key
      if (!identical(input$poll, o$poll)) updateSelectInput(session, "poll", selected = o$poll)
      updateSelectInput(session, "category", choices = tp_poll_categories(o$poll), selected = cat_home)
      if (identical(input$poll, o$poll) && identical(input$category, cat_home))
        updateRadioButtons(session, "button", selected = o$key)
    })

    observeEvent(session$clientData$url_hash, {
      link <- read_poll_link(session$clientData$url_hash)
      if (!is.null(link)) {
        updateSelectInput(session, "poll", selected = link$poll)
        if (nzchar(link$key)) {
          pending$key <- link$key; pending$by <- link$by; pending$for_key <- link$key
          updateSelectInput(session, "category", choices = tp_poll_categories(link$poll),
                            selected = tp_home(link$key)$category)
        }
      }
      link_read(TRUE)
    }, once = TRUE)

    # A new poll lists its own categories; the chosen category stays when it can.
    observeEvent(input$poll, {
      cats <- tp_poll_categories(input$poll)
      want <- if (!is.null(pending$key)) tp_home(pending$key)$category else isolate(input$category)
      updateSelectInput(session, "category", choices = cats,
                        selected = if (!is.null(want) && want %in% cats) want else cats[1])
    }, ignoreInit = TRUE)

    place <- reactive({
      req(input$poll, input$category)
      tp_poll_place(input$poll, input$category)
    })
    # A link opens the button at its home row; otherwise the radio chosen stays.
    output$buttons <- renderUI({
      x <- place(); req(nrow(x) > 0)
      keep <- isolate(input$button)
      pk <- which(x$button_key %in% pending$key)
      sel <- if (length(pk)) x$value[pk[order(x$placement[pk] != "home")][1]]
             else if (!is.null(keep) && keep %in% x$value) keep else x$value[1]
      tp_radio(session$ns("button"), "Question", x, sel)
    })
    cur_key <- reactive({
      x <- place(); req(nrow(x) > 0)
      if (!is.null(input$button) && input$button %in% x$value) tp_value_key(input$button) else x$button_key[1]
    })
    observeEvent(input$button, { if (identical(tp_value_key(input$button), pending$key)) pending$key <- NULL })

    spec <- reactive({
      k <- cur_key(); req(k %in% tp_poll_keys(input$poll))
      tp_spec(k, poll = input$poll)
    })
    pg <- tp_page_server(input, output, session, spec, pending)

    observe({
      req(link_read(), active())
      s <- spec()
      by <- if (pg$cur_set() == "All") "" else pg$cur_set()
      updateQueryString(poll_link(s$poll, s$key, by), mode = "replace")
    })

    rating_go <- tp_rating_redirect(input, session)
    list(across = reactive({
      req(input$across)
      list(key = input$across, by = if (pg$cur_set() == "All") "" else isolate(pg$cur_set()))
    }),
    rating_go = rating_go)
  })
}
