# Poll Dashboard
#
# Five tabs, modeled on the CES apps (CES Files folder), styled with the SLU
# design system (08 Style), and built to work on phones:
#   Question Search  a searchable table of the questions that have a category
#                    on Questions by Topic, June 2020 to August 2026 (this file)
#   Issue Ratings    one graph per question over time, with a demographic
#                    filter, from R/issue_trends.R, which Shiny loads automatically.
#   Approval Ratings the same for approval of officeholders, with a menu of
#                    current and past officeholders (R/issue_trends.R).
#   Questions by Topic  every reported question by Category, Topic and
#                    Question, from Steve's navigation and results files
#                    (R/topics.R). It replaces the Policy Trends tab.
#   Questions by Poll   the same questions by Poll, Category and Question; a
#                    page shows that poll only (R/topics.R).
#
# The folder is still called question-search so the published link keeps working.
#
# Branding: the page does not name the poll for now (Aditi, November 14, 2026).
# It shows the placeholder in `poll_name` below. To put the real name back,
# change that one line. The logo is kept in the repo's branding/ folder.
#
# Data (all in data/, each built by a script in data-raw/):
#   question_catalog.csv        the questions, from the Master Codebook
#                               (build_question_catalog.R)
#   question_results.csv        each question's overall weighted result
#   question_results_notes.csv  why some questions have no result
#                               (both from build_question_results.R)
#   published_graphs.csv        questions that have a published graph
#   crosstab_links.csv          each poll's crosstabs PDF on the poll website
#                               (both from build_published_graphs.R)
#   issue_trend_*.csv, poll_dates.csv   the Issue Ratings and Approval Ratings tabs
#                               (issue-graphs/build_all_issue_graphs.R)
#
# Run locally from the repo root:  shiny::runApp("apps/question-search")

library(shiny)
library(bslib)
library(DT)
library(dplyr)
library(htmltools)

# ---- Name shown on the page -------------------------------------------------

# Placeholder until the branding is decided. Every place the page names the
# poll uses this, so this is the only line to change.
poll_name <- "Poll"

# ---- Data ------------------------------------------------------------------

catalog <- read.csv("data/question_catalog.csv",
                    stringsAsFactors = FALSE, na.strings = "",
                    encoding = "UTF-8") |>
  mutate(
    wave_date = as.Date(wave_date),
    # One lowercase string per question that the search box looks through:
    # question wording and short description. The question ID is not shown
    # any more (Aditi, December 18, 2026), so it is not searched either.
    search_text = tolower(paste(wording, description))
  ) |>
  arrange(desc(wave_date), codebook_row)

# Only questions that have a category on Questions by Topic are searched
# (Aditi, December 18, 2026): those on a topic button (button-questions.csv)
# and the ratings listed under a category's Related ratings
# (related-rating-links.csv). Steve's files name a question "<poll>_<ID>",
# for example AUG26_POLS001. A question whose parts are separate rows in the
# catalog is matched by its parts: "_hours" and "_minutes" (FEB25_EDU003),
# "_m_1" ... (AUG26_POLS064), and each item of a checklist whose whole is
# "<ID>_all" (AUG24_EDU005_all).
topic_ids <- unique(c(
  read.csv("data/button-questions.csv", stringsAsFactors = FALSE, encoding = "UTF-8")$id,
  read.csv("data/related-rating-links.csv", stringsAsFactors = FALSE, encoding = "UTF-8")$id))
poll_abbrevs <- read.csv("data/question-directory.csv", stringsAsFactors = FALSE,
                         encoding = "UTF-8") |> distinct(poll, poll_abbrev)
has_topic <- function(id) {
  id %in% topic_ids |
    sub("_(hours|minutes|m_[0-9]+)$", "", id) %in% topic_ids |
    paste0(sub("_[0-9]+$", "", id), "_all") %in% topic_ids
}
catalog <- catalog |>
  mutate(topic_id = paste0(poll_abbrevs$poll_abbrev[match(wave_name, poll_abbrevs$poll)], "_", variable)) |>
  filter(has_topic(topic_id))

# Short descriptions rewritten to be readable (Aditi, December 22, 2026):
# data/short_descriptions.csv, one per question shown, written from each
# question's wording, answer options and codebook description. The table
# shows these; the codebook's own description is still searched, so the
# words people searched before still find a question. A question missing
# from the file shows the codebook's description.
short_desc <- read.csv("data/short_descriptions.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
catalog <- catalog |>
  mutate(short_description = coalesce(
           short_desc$short_description[match(paste(wave_code, variable),
                                              paste(short_desc$wave_code, short_desc$variable))],
           description),
         search_text = paste(search_text, tolower(short_description)))

# ---- Results chart for each question ----------------------------------------

# One row per answer option (or one row for a numeric question). Shares are
# stored unrounded and rounded once here, as the poll's conventions require.
results <- read.csv("data/question_results.csv", stringsAsFactors = FALSE,
                    na.strings = "", encoding = "UTF-8")
result_notes <- read.csv("data/question_results_notes.csv", stringsAsFactors = FALSE,
                         encoding = "UTF-8")
published <- read.csv("data/published_graphs.csv", stringsAsFactors = FALSE,
                      encoding = "UTF-8")
crosstab_links <- read.csv("data/crosstab_links.csv", stringsAsFactors = FALSE,
                           encoding = "UTF-8")

# Big numbers (dollar amounts) get commas; small ones (0 to 100 sliders) one decimal.
show_number <- function(x) {
  ifelse(abs(x) >= 1000, format(round(x), big.mark = ",", trim = TRUE),
         format(round(x, 1), nsmall = 1, trim = TRUE))
}
asked_note <- function(n) {
  sprintf('<div class="res-note">Weighted results (%s respondents).</div>',
          format(n, big.mark = ","))
}

# A bar chart drawn with plain HTML: one line per answer option.
option_charts <- results |>
  filter(kind == "options") |>
  arrange(wave_code, variable, option_order) |>
  mutate(pct = round(100 * share),
         line = sprintf(
           '<div class="res-row"><span class="res-lab">%s</span><span class="res-track"><span class="res-bar" style="width:%d%%"></span></span><span class="res-pct">%d%%</span></div>',
           htmlEscape(option), pct, pct)) |>
  group_by(wave_code, variable) |>
  summarise(chart = paste0('<div class="res" role="img" aria-label="Bar chart of answers">',
                           paste(line, collapse = ""), '</div>', asked_note(first(n))),
            .groups = "drop")

number_charts <- results |>
  filter(kind == "numeric") |>
  transmute(wave_code, variable,
            chart = paste0(sprintf('<div class="res-num">Mean: <strong>%s</strong> <span>Median: <strong>%s</strong></span></div>',
                                   show_number(mean), show_number(median)),
                           asked_note(n)))

charts <- bind_rows(option_charts, number_charts)

# A small document icon for the crosstabs link (drawn inline, no icon package).
pdf_icon <- paste0(
  '<svg aria-hidden="true" width="13" height="15" viewBox="0 0 13 15" fill="none" stroke="currentColor" stroke-width="1.4">',
  '<path d="M1.5 1h6.5l3.5 3.5v9.5h-10z"/><path d="M8 1v3.5h3.5"/></svg>')
# The "Graph" button's icon: a small bar graph, drawn like the PDF icon.
graph_icon <- paste0(
  '<svg aria-hidden="true" width="14" height="15" viewBox="0 0 14 15" fill="none" stroke="currentColor" stroke-width="1.4">',
  '<path d="M1 1v13h12"/><path d="M4 11.5v-4M7.5 11.5v-8M11 11.5v-6"/></svg>')

catalog <- catalog |>
  left_join(charts, by = c("wave_code", "variable")) |>
  left_join(result_notes |> select(wave_code, variable, why), by = c("wave_code", "variable")) |>
  left_join(published, by = c("wave_code", "variable")) |>
  left_join(crosstab_links, by = "wave_code") |>
  mutate(
    chart = coalesce(chart, sprintf('<span class="res-none">No chart, because %s.</span>',
                                    coalesce(why, "no result is available"))),
    # Every question links to its poll's crosstabs PDF, as a small icon in its
    # own column. The library does not record each graph's own web address,
    # and not every question is in the crosstabs, so the link is to the whole
    # poll's crosstabs.
    crosstab_link = sprintf(
      '<a class="xtab" href="%s" target="_blank" rel="noopener" title="%s crosstabs (PDF on the poll website)" aria-label="%s crosstabs, PDF on the poll website">%s<span>PDF</span></a>',
      htmlEscape(crosstab_url, attribute = TRUE), htmlEscape(wave_name, attribute = TRUE),
      htmlEscape(wave_name, attribute = TRUE), pdf_icon),
    graph_link = ifelse(is.na(graph_title),
      '<span class="res-none">No published graph is listed for this question.</span>',
      sprintf('&ldquo;%s&rdquo;', htmlEscape(graph_title)))
  )

# Choices for the "Poll" filter, newest first. Each poll is one wave. The value
# is the wave code (the project's key for a wave); the label is the readable name.
waves <- catalog |> distinct(wave_code, wave_name, wave_date) |> arrange(desc(wave_date))
wave_choices <- setNames(waves$wave_code, waves$wave_name)

first_wave <- waves$wave_name[nrow(waves)]
last_wave  <- waves$wave_name[1]

# The trend tabs shown. Policy Trends is replaced by Questions by Topic (R/topics.R);
# its rows in data/issue_trend_*.csv are no longer used.
# Approval Ratings comes before Issue Ratings (Aditi, December 22, 2026).
shown_trend_tabs <- setdiff(trend_tabs, "Policy Trends")
shown_trend_tabs <- shown_trend_tabs[order(shown_trend_tabs != "Approval Ratings")]

# ---- Graph button: each question's own page ------------------------------------
# The "Graph" button (first called "Full Results") opens the question's page with every group set
# (Aditi, December 18, 2026). A question on a topic button opens on Questions
# by Poll, at its own poll; a related rating with no button opens on Issue
# Ratings or Approval Ratings. Questions are matched to buttons as in
# has_topic() above.
button_members <- read.csv("data/button-questions.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
topic_button <- function(id, poll) {
  ids  <- c(id, sub("_(hours|minutes|m_[0-9]+)$", "", id), paste0(sub("_[0-9]+$", "", id), "_all"))
  keys <- unique(button_members$button_key[button_members$id %in% ids])
  keys <- keys[keys %in% tp_poll_keys(poll)]
  if (length(keys)) keys[1] else NA_character_
}
# Each poll's question ID(s) in the ratings tabs shown ("POLS001a and POLS001b").
rating_ids <- trend_polls[trend_polls$issue %in% trend_questions$issue[trend_questions$issue_group %in% shown_trend_tabs], ]
rating_ids <- do.call(rbind, lapply(seq_len(nrow(rating_ids)), function(i)
  data.frame(issue = rating_ids$issue[i], series_id = rating_ids$series_id[i], wave_code = rating_ids$wave_code[i],
             variable = strsplit(rating_ids$question_id[i], " and ", fixed = TRUE)[[1]])))
# A June 2020 question asked of two halves ("POLS001a and POLS001b") also has
# a combined row in the catalog ("POLS001"); it opens the same graph.
halves <- rating_ids[duplicated(rating_ids[c("issue", "series_id", "wave_code")]) |
                     duplicated(rating_ids[c("issue", "series_id", "wave_code")], fromLast = TRUE), ]
halves$variable <- sub("[ab]$", "", halves$variable)
rating_ids <- unique(rbind(rating_ids, halves))
catalog <- catalog |>
  mutate(row_key   = paste(wave_code, variable),
         full_poll = sub("_.*$", "", topic_id),
         full_key  = mapply(topic_button, topic_id, full_poll, USE.NAMES = FALSE),
         full_issue  = rating_ids$issue[match(row_key, paste(rating_ids$wave_code, rating_ids$variable))],
         full_series = rating_ids$series_id[match(row_key, paste(rating_ids$wave_code, rating_ids$variable))],
         full_link = ifelse(is.na(full_key) & is.na(full_series), "", sprintf(
           paste0('<button type="button" class="xtab full-res" title="Graph of every group, and the results table" ',
                  'aria-label="Graph of every group, and the results table" ',
                  'onclick="Shiny.setInputValue(\'full_results\', \'%s\', {priority: \'event\'})">%s<span>Graph</span></button>'),
           row_key, graph_icon))) |>
  select(-topic_id)

# ---- Look ------------------------------------------------------------------

# SLU design system colors (tokens/colors.css). Brandon Grotesque is not used
# on the dashboard (Steve, November 8, 2026); Oswald is the design system's
# own stand-in for headings, and Archivo Narrow is its face for tables.
slu_blue  <- "#003DA5"
grand_blue <- "#00244D"

theme <- bs_theme(
  version = 5,
  preset = "flatly",
  primary = slu_blue,
  secondary = grand_blue,
  bg = "#FFFFFF",
  fg = "#1A1A1A",
  base_font = font_google("Archivo Narrow", local = FALSE),
  heading_font = font_google("Oswald", local = FALSE),
  "link-color" = slu_blue,
  "border-radius" = "6px",
  # Flatly colors its page buttons teal; use SLU blues instead.
  "pagination-bg" = slu_blue,
  "pagination-color" = "#FFFFFF",
  "pagination-border-color" = slu_blue,
  "pagination-hover-bg" = grand_blue,
  "pagination-hover-border-color" = grand_blue,
  "pagination-active-bg" = grand_blue,
  "pagination-active-border-color" = grand_blue,
  "pagination-disabled-bg" = "#C8C9C7",
  "pagination-disabled-color" = "#FFFFFF",
  "pagination-disabled-border-color" = "#C8C9C7"
)

app_css <- "
  body { background: #f6f7f8; }
  .app-header { background: #fff; border-bottom: 4px solid #003DA5; padding: 16px 0 12px; margin-bottom: 20px; }
  .app-header img { max-width: 100%; height: auto; max-height: 34px; display: block; }
  .app-header h1 { font-size: 1.35rem; text-transform: uppercase; letter-spacing: .06em;
                   color: #00244D; margin: 12px 0 0; }
  .intro { color: #555; font-size: 1.05rem; margin-bottom: 4px; }
  .card { border: 1px solid #e6e6e6; box-shadow: 0 1px 3px rgba(0,0,0,.08); border-radius: 10px; }
  .form-control:focus, .selectize-input.focus { border-color: #53C3EE; box-shadow: 0 0 0 .2rem rgba(83,195,238,.35); }
  .result-count { color: #555; margin: 4px 0 10px; font-size: .98rem; }
  table.dataTable td { vertical-align: top; font-size: 1rem; line-height: 1.35; }
  table.dataTable thead th { color: #00244D; }
  table.dataTable td.dtr-control { white-space: nowrap; }
  .app-header .poll-name { font-family: Oswald, sans-serif; font-size: 1.5rem; font-weight: 600;
                           color: #003DA5; line-height: 1.1; }
  table.dataTable td.qid { white-space: nowrap; color: #555; font-size: .9rem;
                           font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
  table.dataTable ul.dtr-details { width: 100%; }
  table.dataTable ul.dtr-details li { padding: 6px 0; }
  .res { max-width: 640px; margin-top: 4px; }
  .res-row { display: grid; grid-template-columns: minmax(7rem, 14rem) 1fr 3rem; gap: 8px;
             align-items: center; padding: 2px 0; }
  .res-lab { font-size: .95rem; line-height: 1.2; white-space: normal; }
  .res-track { background: #e9ecef; border-radius: 3px; height: 14px; display: block; }
  .res-bar { background: #003DA5; border-radius: 3px; height: 14px; display: block; min-width: 1px; }
  .res-pct { text-align: right; font-variant-numeric: tabular-nums; font-weight: 600; }
  .res-num span { margin-left: 1.25rem; }
  table.dataTable td.xtab-cell { white-space: nowrap; }
  .xtab { display: inline-flex; align-items: center; gap: 3px; font-size: .85rem; font-weight: 600;
           text-decoration: none; color: #003DA5; border: 1px solid #c9d6ec; border-radius: 4px;
           padding: 1px 6px; line-height: 1.4; }
  .xtab:hover, .xtab:focus { background: #003DA5; color: #fff; border-color: #003DA5; }
  /* The Graph button looks exactly like the PDF link beside it. */
  button.full-res { background: #fff; font-family: inherit; margin: 0 6px 0 0; cursor: pointer;
                    vertical-align: middle; }
  a.xtab { vertical-align: middle; }
  .res-note, .res-none { color: #666; font-size: .9rem; }
  .res-note { margin-top: 4px; white-space: normal; }
  @media (max-width: 575.98px) {
    .res-row { grid-template-columns: 1fr 3rem; row-gap: 0; }
    .res-lab { grid-column: 1 / -1; }
  }
  table.dataTable .dtr-title { display: block; font-weight: 600; color: #00244D; }
  table.dataTable td.dtr-control:before { color: #003DA5; }
  footer.app-footer { color: #767676; font-size: .9rem; padding: 18px 0 28px; }
  .nav-underline { margin-bottom: 14px; }
  .nav-underline .nav-link { font-family: Oswald, sans-serif; font-size: 1.05rem; color: #00244D; }
  .nav-underline .nav-link.active { color: #003DA5; }
  .trend-controls .form-label, .trend-controls .control-label { font-family: Oswald, sans-serif;
      font-weight: 500; color: #00244D; font-size: 1.05rem; }
  .trend-controls .radio label, .trend-controls .form-check-label { line-height: 1.25; }
  .trend-controls .shiny-options-group { max-height: 46vh; overflow-y: auto; }
  @media (min-width: 992px) { .trend-controls .shiny-options-group { max-height: none; } }
  .trend-hint { color: #767676; font-size: .88rem; margin: 4px 0 0; }
  .trend-title { font-size: 1.3rem; color: #00244D; margin: 0 0 2px; }
  .trend-showing { font-weight: 600; margin: 2px 0 0; }
  .trend-asked { color: #767676; font-size: .92rem; margin: 0 0 6px; }
  .trend-legend { display: flex; flex-wrap: wrap; gap: 4px 16px; font-size: .95rem; margin-bottom: 2px; }
  .trend-legend span { display: inline-flex; align-items: center; gap: 6px; }
  .trend-legend i { width: 18px; height: 4px; border-radius: 2px; display: inline-block; }
  .trend-legend i.box { width: 12px; height: 12px; }
  .trend-note { color: #555; font-size: .92rem; margin: 6px 0 0; }
  .trend-details { margin-top: 10px; }
  .trend-graph .card-body { position: relative; }
  .trend-title { padding-right: 40px; }
  .trend-copy { position: absolute; top: 10px; right: 10px; padding: 4px 6px; color: #003DA5;
                border: 1px solid transparent; border-radius: 6px; line-height: 0; }
  .trend-copy:hover, .trend-copy:focus-visible { background: #eef3fa; border-color: #c9d6ec; color: #00244D; }
  .trend-copied { display: none; position: absolute; right: 100%; top: 50%; transform: translateY(-50%);
                  margin-right: 4px; font-size: .85rem; line-height: 1.2; color: #00244D;
                  background: #fff; padding: 1px 4px; white-space: nowrap; }
  .trend-copy.copied .trend-copied { display: inline; }
  .trend-details summary { cursor: pointer; color: #003DA5; }
  .trend-h3 { font-size: 1rem; color: #00244D; margin: 12px 0 4px; }
  .trend-moe { padding-left: 18px; margin: 4px 0; }
  .trend-wording { background: #f3f5f8; border-left: 3px solid #003DA5; border-radius: 4px;
                   padding: 8px 12px; margin: 4px 0 10px; font-size: .95rem; }
  .trend-wording p { margin: 0 0 4px; }
  .trend-wording p:last-child { margin-bottom: 0; }
  .trend-wording ul { margin: 0 0 4px; padding-left: 18px; }
  .trend-wording b { color: #00244D; }
  .trend-table-wrap { overflow-x: auto; }
  .trend-table { border-collapse: collapse; font-size: .95rem; margin: 4px 0 6px; }
  .trend-table th, .trend-table td { padding: 3px 10px 3px 0; border-bottom: 1px solid #e6e6e6;
                                     white-space: nowrap; text-align: left; }
  .trend-table thead th { color: #00244D; font-weight: 600; border-bottom: 2px solid #C8C9C7; }
  .trend-table tbody th { font-weight: 600; }
  .trend-table .num { text-align: right; font-variant-numeric: tabular-nums; padding-left: 10px; }
  .trend-moe .qid { color: #555; font-size: .85rem; font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
  @media (max-width: 575.98px) {
    .app-header h1 { font-size: 1.1rem; }
    table.dataTable td { font-size: .95rem; }
  }
  /* Text size menu (Aditi, December 22, 2026). Large is the size the page
     had before. The page's text is set in rem, so the root size scales it all;
     bar and line graph labels follow too (text_size_js). The root sizes are
     added from text_sizes below. */
  /* The header and the tabs keep one size whatever the text size (Aditi,
     December 22, 2026), so their sizes are in px. The tabs are at the Large
     values; the header is slightly larger than before (24 and 21.6 px). */
  .app-header .poll-name { font-size: 28px !important; }
  .app-header h1 { font-size: 25px !important; }
  .nav-underline { --bs-nav-underline-gap: 16px; --bs-nav-underline-border-width: 2px;
                   --bs-nav-link-padding-x: 0; --bs-nav-link-padding-y: 8px; }
  .nav-underline .nav-link { font-size: 16.8px !important; }
  .text-size-label, .text-size select { font-size: 13.6px !important; }
  @media (max-width: 575.98px) { .app-header h1 { font-size: 20px !important; } }
  .header-row { display: flex; justify-content: space-between; align-items: flex-start; gap: 12px; }
  .text-size { display: flex; align-items: center; gap: 6px; justify-content: flex-end; }
  .text-size-label { color: #555; margin: 0; white-space: nowrap; }
  .text-size select { width: auto; padding: 2px 28px 2px 8px; line-height: 1.4; color: #003DA5;
                      border-color: #c9d6ec; background-position: right 8px center; }
"

# ---- Text size menu ---------------------------------------------------------
# Compact, Regular, Large or Extra large (Aditi, December 22, 2026; Large is
# the size the page had before and the default). The choice is kept in this
# browser (localStorage), set on <html> before the page draws, and needs
# nothing from the server. The header and the tabs do not change.
# text_sizes: for each, the page's root size and the scale for bar graph
# labels and for line graph labels (13 px at Large).
text_sizes <- list(compact = list(label = "Compact",     root = 0.85,  bars = 0.65, lines = 0.85),
                   regular = list(label = "Regular",     root = 0.925, bars = 0.8,  lines = 0.925),
                   large   = list(label = "Large",       root = 1,     bars = 1,    lines = 1),
                   xlarge  = list(label = "Extra large", root = 1.075, bars = 1.1,  lines = 1.1))
js_sizes <- function(what) paste0("{", paste(sprintf("%s: %s", names(text_sizes),
                                                      sapply(text_sizes, `[[`, what)), collapse = ", "), "}")
text_size_js <- sprintf("
(function () {
  var bars = %s, lines = %s, size = 'large';
  try { var v = localStorage.getItem('slupollTextSize'); if (bars[v]) size = v; } catch (e) {}
  document.documentElement.setAttribute('data-text-size', size);
  // Bar graph labels: slupollScaleBarFonts() (R/issue_trends.R) asks for this.
  window.slupollBarScale = function () {
    return bars[document.documentElement.getAttribute('data-text-size')] || 1;
  };
  // Line graph labels: slupollScaleLineFonts() asks for this.
  window.slupollLineScale = function () {
    return lines[document.documentElement.getAttribute('data-text-size')] || 1;
  };
  window.slupollSetTextSize = function (v) {
    if (!bars[v]) return;
    document.documentElement.setAttribute('data-text-size', v);
    try { localStorage.setItem('slupollTextSize', v); } catch (e) {}
    var menu = document.getElementById('text-size-menu');
    if (menu && menu.value !== v) menu.value = v;
    document.querySelectorAll('.js-plotly-plot').forEach(function (el) {
      if (el._slupollApply) { el._slupollFont = null; el._slupollApply(); }
    });
    window.dispatchEvent(new Event('resize'));   // tables and menus re-measure
  };
  document.addEventListener('DOMContentLoaded', function () { window.slupollSetTextSize(size); });
})();", js_sizes("bars"), js_sizes("lines"))
app_css <- paste0(app_css, paste(sprintf("html[data-text-size=\"%s\"] { font-size: %s%%; }",
                                         names(text_sizes), 100 * sapply(text_sizes, `[[`, "root")),
                                 collapse = "\n"))
# A plain menu, not a Shiny input: the choice never goes to the server.
text_size_control <- div(class = "text-size",
  tags$label(class = "text-size-label", `for` = "text-size-menu", "Text size"),
  tags$select(id = "text-size-menu", class = "form-select form-select-sm",
              onchange = "slupollSetTextSize(this.value)",
              lapply(names(text_sizes), function(k)
                tags$option(value = k, selected = if (k == "large") NA, text_sizes[[k]]$label))))

# ---- UI --------------------------------------------------------------------

ui <- page_fluid(
  theme = theme,
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$script(HTML(text_size_js)),
    tags$style(HTML(app_css))
  ),
  title = paste(poll_name, "Dashboard"),

  div(class = "app-header",
    div(class = "container-lg",
      div(class = "header-row",
        div(div(class = "poll-name", poll_name), h1("Dashboard")),
        text_size_control)
    )
  ),

  div(class = "container-lg",
   # Question Search, then one tab per group of issues (Issue Ratings, then
   # Policy Trends: Abortion, Guns, Transgender care).
   do.call(navset_underline, c(list(id = "tab", selected = "Question Search",
    # First tab: a plain link to the poll's home page (Aditi, December 18,
    # 2026). It opens in a new browser tab so the dashboard stays open.
    nav_item(tags$a(class = "nav-link", href = "https://www.slu.edu/poll",
                    target = "_blank", rel = "noopener", "SLU/YouGov Poll Home Page")),
    nav_panel("Question Search",
    p(class = "intro",
      sprintf("Search the wording of questions asked on the SLU/YouGov Poll, %s to %s.",
              first_wave, last_wave)),
    p(class = "intro",
      "Type one or more words. A question is shown if it contains all of them, in its wording",
      "or its short description. Tap the arrow beside a poll to see",
      "a chart of the results, the answer options and the margin of error.",
      "Graph opens the question's own page, with every group and a table of results.",
      "The PDF link opens that poll's crosstabs on the poll website; not every",
      "question is in them."),

    card(
      card_body(
        layout_columns(
          col_widths = breakpoints(sm = 12, md = c(8, 4)),
          textInput("search_terms", "Search questions",
                    placeholder = "Try: abortion, taxes, Medicaid",
                    width = "100%"),
          selectizeInput("waves", "Poll", choices = wave_choices, multiple = TRUE,
                         width = "100%",
                         options = list(placeholder = "All polls",
                                        plugins = list("remove_button")))
        ),
        div(class = "result-count", textOutput("result_count", inline = TRUE)),
        DTOutput("results")
      )
    )
    # (The footer about the Master Codebook and question IDs was removed at
    # Aditi's request, December 18, 2026.)
    )),
    lapply(seq_along(shown_trend_tabs), function(i)
      nav_panel(shown_trend_tabs[i], issue_trends_ui(paste0("trends", i), shown_trend_tabs[i]))),
    # Questions by Topic (R/topics.R) takes the place of Policy Trends (DECISIONS D17, D36).
    list(nav_panel("Questions by Topic", topics_ui("topics")),
         nav_panel("Questions by Poll", polls_ui("polls")))
   ))
  )
)

# ---- Server ----------------------------------------------------------------

server <- function(input, output, session) {

  # A link to a trend graph (it has "#issue=" in it) opens that issue's tab; a
  # link to a topic page ("#topic=") opens Questions by Topic, and to a poll
  # page ("#poll=") Questions by Poll. Old Policy Trends links (Abortion, Guns,
  # Transgender care) open Questions by Topic at its first page.
  observeEvent(session$clientData$url_hash, {
    hash <- session$clientData$url_hash
    link_tab <- if (!is.null(read_poll_link(hash))) "Questions by Poll"
                else if (!is.null(read_topic_link(hash))) "Questions by Topic" else trend_tab_for_link(hash)
    if (identical(link_tab, "Policy Trends")) link_tab <- "Questions by Topic"
    if (!is.null(link_tab)) nav_select("tab", link_tab)
  }, once = TRUE)
  # The "Graph" button on Question Search opens a question on another tab.
  open_rating <- reactiveVal(NULL)
  open_poll   <- reactiveVal(NULL)
  lapply(seq_along(shown_trend_tabs), function(i) {
    issue_trends_server(paste0("trends", i), shown_trend_tabs[i],
                        active = reactive(identical(input$tab, shown_trend_tabs[i])),
                        open = open_rating)
  })
  open_topic <- reactiveVal(NULL)
  topics <- topics_server("topics", active = reactive(identical(input$tab, "Questions by Topic")),
                          open = open_topic)
  polls <- polls_server("polls", active = reactive(identical(input$tab, "Questions by Poll")),
                        open = open_poll)
  observeEvent(input$full_results, {
    r <- catalog[catalog$row_key == input$full_results, ]
    req(nrow(r) == 1)
    if (!is.na(r$full_key)) {
      open_poll(list(poll = r$full_poll, key = r$full_key, at = Sys.time()))
      nav_select("tab", "Questions by Poll")
    } else if (!is.na(r$full_series)) {
      open_rating(list(issue = r$full_issue, q = r$full_series, at = Sys.time()))
      nav_select("tab", trend_questions$issue_group[match(r$full_issue, trend_questions$issue)])
    }
  })
  # "See this question across polls" on Questions by Poll opens the same
  # question, with the same group set, on Questions by Topic.
  observeEvent(polls$across(), {
    open_topic(c(polls$across(), list(at = Sys.time())))
    nav_select("tab", "Questions by Topic")
  })
  # The Issue Ratings and Approval Ratings categories on Questions by Topic and
  # Questions by Poll go straight to that tab, as it was left.
  observeEvent(topics$rating_go(), nav_select("tab", topics$rating_go()$tab))
  observeEvent(polls$rating_go(), nav_select("tab", polls$rating_go()$tab))
  rating_click <- topics$rating
  # A related-rating link on Questions by Topic opens that question on Issue Ratings.
  observeEvent(rating_click(), {
    i <- match("Issue Ratings", shown_trend_tabs)
    nav_select("tab", "Issue Ratings")
    updateRadioButtons(session, paste0("trends", i, "-question"), selected = rating_click())
  })
  # On the Question Search tab the address bar goes back to the plain link.
  observeEvent(input$tab, {
    if (identical(input$tab, "Question Search")) updateQueryString("#", mode = "replace")
  }, ignoreInit = TRUE)

  # Wait until typing pauses briefly before searching (smoother on phones).
  search_terms <- debounce(reactive(input$search_terms), 300)

  filtered <- reactive({
    out <- catalog

    if (length(input$waves) > 0) {
      out <- out |> filter(wave_code %in% input$waves)
    }

    # Split the search box into words; every word must appear somewhere.
    words <- strsplit(tolower(trimws(search_terms() %||% "")), "\\s+")[[1]]
    words <- words[words != ""]
    for (w in words) {
      out <- out[grepl(w, out$search_text, fixed = TRUE), ]
    }
    out
  })

  output$result_count <- renderText({
    n <- nrow(filtered())
    total <- nrow(catalog)
    if (n == total) {
      sprintf("Showing all %s questions.", format(total, big.mark = ","))
    } else {
      sprintf("%s of %s questions match.", format(n, big.mark = ","),
              format(total, big.mark = ","))
    }
  })

  output$results <- renderDT({
    d <- filtered() |>
      transmute(
        # "Poll" is the wave name. The Question ID column was removed (Aditi,
        # December 18, 2026).
        `Poll` = htmlEscape(wave_name),
        `Question` = htmlEscape(wording),
        `Short description` = htmlEscape(short_description),
        # Graph, then the crosstabs PDF.
        `Results` = paste0(full_link, crosstab_link),
        # Repeated in the drop-down so the whole wording sits with its results.
        `Full question` = htmlEscape(wording),
        `Chart` = chart,
        `Answer options` = htmlEscape(coalesce(answer_options, "")),
        `Margin of error` = ifelse(is.na(moe), "Not listed",
                                   sprintf("plus or minus %s points", moe)),
        `Published graph` = graph_link
      )

    datatable(
      d,
      rownames = FALSE,
      escape = FALSE,          # cells were already escaped above
      selection = "none",
      extensions = "Responsive",
      class = "stripe hover",
      options = list(
        dom = "tip",           # table, info, paging (our own search box replaces DT's)
        pageLength = 25,
        ordering = FALSE,      # keep newest-first order
        responsive = list(details = list(type = "column", target = 0)),
        columnDefs = list(
          # Column numbers start at 0: Poll, Question, Short description,
          # Results (Graph and PDF), then the drop-down only: Full
          # question, Chart, Answer options, Margin of error, Published graph.
          list(className = "dtr-control", orderable = FALSE, targets = 0),
          list(className = "xtab-cell", targets = 3),
          # On a narrow screen keep Poll and Question first, then Results.
          list(responsivePriority = 1, targets = c(0, 1)),
          list(responsivePriority = 2, targets = 3),
          list(className = "desktop", targets = 2),
          list(className = "none", targets = c(4, 5, 6, 7, 8))
        ),
        language = list(
          info = "_START_ to _END_ of _TOTAL_",
          infoEmpty = "",
          zeroRecords = "No questions match. Try fewer or different words, or clear the poll filter.",
          paginate = list(previous = "Previous", `next` = "Next")
        )
      )
    )
  })
}

shinyApp(ui, server)
