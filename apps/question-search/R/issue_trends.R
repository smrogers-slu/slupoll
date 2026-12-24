# Trend tabs (Issue Ratings, Approval Ratings, Policy Trends): one graph per
# question over time, by issue, with a one-at-a-time demographic filter.
#
# Shiny loads every file in this R/ folder automatically before app.R runs.
# Each issue belongs to one tab (its issue_group, set in
# data-raw/issue-graphs/build_all_issue_graphs.R). app.R makes one tab per
# group with issue_trends_ui(id, tab) and issue_trends_server(id, tab).
#
# Data (in data/, built by data-raw/issue-graphs/build_all_issue_graphs.R):
#   issue_trend_questions.csv  one row per graph: issue, title, wording, notes
#   issue_trend_polls.csv      one row per graph per poll: question ID, margin of error
#   issue_trend_results.csv    rounded weighted percents by poll and group; blank
#                              when fewer than 31 people in the group were asked
#   issue_trend_groups.csv     the filter menu: each filter's groups, in order
#   poll_dates.csv             every poll's field dates; dots sit at the middle

# Shiny reads this file before app.R, so it loads its own packages.
library(shiny)
library(bslib)
library(dplyr)
library(plotly)

trend_questions <- read.csv("data/issue_trend_questions.csv", stringsAsFactors = FALSE,
                            na.strings = "", encoding = "UTF-8")
trend_polls     <- read.csv("data/issue_trend_polls.csv", stringsAsFactors = FALSE,
                            na.strings = "", encoding = "UTF-8")
trend_results   <- read.csv("data/issue_trend_results.csv", stringsAsFactors = FALSE,
                            na.strings = "", encoding = "UTF-8")
trend_groups    <- read.csv("data/issue_trend_groups.csv", stringsAsFactors = FALSE,
                            encoding = "UTF-8")
poll_dates      <- read.csv("data/poll_dates.csv", stringsAsFactors = FALSE,
                            encoding = "UTF-8") |>
  mutate(field_mid = as.Date(field_mid))

trend_results$filter[is.na(trend_results$filter)] <- ""

# Each poll's own wording, from the question catalog (Master Codebook). A
# June 2020 point that combines two halves ("POLS013a and POLS013b") uses
# the first half's wording; the halves were asked the same question.
trend_catalog <- read.csv("data/question_catalog.csv", stringsAsFactors = FALSE,
                          na.strings = "", encoding = "UTF-8")
trend_polls$wording <- trend_catalog$wording[match(
  paste(trend_polls$wave_code, sub(" .*", "", trend_polls$question_id)),
  paste(trend_catalog$wave_code, trend_catalog$variable))]
trend_polls$wording[is.na(trend_polls$wording)] <-
  trend_questions$wording[match(paste(trend_polls$issue, trend_polls$series_id)[is.na(trend_polls$wording)],
                                paste(trend_questions$issue, trend_questions$series_id))]
trend_questions$categories_combined[is.na(trend_questions$categories_combined)] <- ""
trend_issues  <- unique(trend_questions$issue)
# The trend tabs, in order, and the issues in each.
trend_tabs <- unique(trend_questions$issue_group)
issues_in_tab <- function(tab) unique(trend_questions$issue[trend_questions$issue_group == tab])
# The tab a link belongs to (NULL when the link has no known issue in it).
trend_tab_for_link <- function(hash) {
  link <- read_trend_link(hash, trend_issues)
  if (is.null(link)) NULL else trend_questions$issue_group[match(link$issue, trend_questions$issue)]
}
trend_filters <- unique(trend_groups$filter)
min_n_shown   <- 31

# Tabs whose "Results and margins of error by poll" section is a table of
# every answer by poll, with no Numbers section (Issue Ratings, December 3,
# 2026; Approval Ratings, December 18, 2026).
ratings_tabs <- c("Issue Ratings", "Approval Ratings")
# The menu above the questions, and the questions' own label. On Approval
# Ratings the menu chooses current or past officeholders and each question is
# an office (Aditi, December 18, 2026).
issue_menu_label    <- function(tab) if (tab == "Approval Ratings") "Officeholders" else "Issue"
question_menu_label <- function(tab) if (tab == "Approval Ratings") "Office" else "Question"

# A line is broken where a question went unasked for two or more polls in a
# row (for example President Trump, not asked from July 2021 to August 2024),
# so it does not run across years with no results. One missed poll is
# bridged, as before.
max_polls_bridged <- 1
# For each poll in `waves` (in time order): TRUE when the line breaks after it.
breaks_after <- function(waves) {
  idx <- match(waves, poll_dates$wave_code[order(poll_dates$field_mid)])
  c(diff(idx) - 1 > max_polls_bridged, FALSE)
}
# The polls not asked inside each break, for the note under the graph.
break_spans <- function(waves) {
  all_w <- poll_dates[order(poll_dates$field_mid), ]
  idx <- match(waves, all_w$wave_code)
  at <- which(breaks_after(waves))
  vapply(at, function(i) {
    miss <- all_w$wave_name[(idx[i] + 1):(idx[i + 1] - 1)]
    paste(miss[1], "to", miss[length(miss)])
  }, "")
}
# Put an empty point after each break, which plotly leaves as a gap.
# (Indexing keeps dates as dates.)
with_breaks <- function(x, brk, fill) {
  idx <- unlist(lapply(seq_along(x), function(i) if (brk[i]) c(i, NA) else i))
  out <- x[idx]
  out[is.na(idx)] <- fill
  out
}

# Design-system colors, in answer order; "Not sure" is always gray.
# Never red and never orange (05 Analysis Conventions, section 8).
answer_colors <- c("#00244D", "#53C3EE", "#795D3E", "#003DA5")
not_sure_gray <- "#8C8E8C"
# A question with more than four answers besides Not sure (top priority has
# five) adds the design system's lighter blue and bronze, so no two answers
# share a color.
extra_answer_colors <- c("#B39977", "#8FB3DD")
color_for <- function(cats) {
  out <- rep(not_sure_gray, length(cats))
  others <- tolower(cats) != "not sure"
  pal <- if (sum(others) > length(answer_colors)) c(answer_colors, extra_answer_colors) else answer_colors
  out[others] <- pal[(seq_len(sum(others)) - 1) %% length(pal) + 1]
  setNames(out, cats)
}
# Every answer of a five-answer question (for example Excellent, Good, Fair,
# Poor): blues for the positive answers, bronze for the negative ones, gray
# for "Not sure" (design system; no red or orange).
ordered_colors <- function(cats) {
  others <- tolower(cats) != "not sure"
  pal <- switch(as.character(sum(others)),
    "2" = c("#00244D", "#795D3E"),
    "3" = c("#00244D", "#8FB3DD", "#795D3E"),
    "4" = c("#00244D", "#4F86C6", "#B39977", "#795D3E"),
    answer_colors)
  out <- rep(not_sure_gray, length(cats))
  out[others] <- pal[(seq_len(sum(others)) - 1) %% length(pal) + 1]
  setNames(out, cats)
}
# A question asked in this many polls or more is a line graph; asked in
# fewer (3 or less), it is grouped bars (Aditi, December 3, 2026).
min_polls_for_lines <- 4

# With more than this many polls, only the first and latest dots get a label.
max_all_labels <- 4

questions_for <- function(issue) {
  q <- trend_questions[trend_questions$issue == issue, ]
  q <- q[order(q$question_order), ]
  setNames(q$series_id, q$title)
}

# Short names for issues in links, e.g. "Issue Ratings" -> "issue-ratings".
issue_slug <- function(x) gsub("[^a-z0-9]+", "-", tolower(x))

# Links to a view look like
#   .../#issue=issue-ratings&q=race_relations&by=Race&g=Black&view=all
# This reads one into a list (NULL when the link has no issue in it).
read_trend_link <- function(hash, issues) {
  if (is.null(hash) || !nzchar(hash)) return(NULL)
  parts <- parseQueryString(sub("^#", "", hash))
  issue <- issues[issue_slug(issues) == (parts$issue %||% "")]
  if (length(issue) != 1) return(NULL)
  list(issue = issue, q = parts$q %||% "", by = parts$by %||% "", g = parts$g %||% "",
       # Links from before December 3, 2026 say "stacked" for every answer.
       view = sub("^stacked$", "all", parts$view %||% "summary"))
}
trend_link <- function(issue, q, by, g, view = "summary") {
  enc <- function(x) URLencode(x, reserved = TRUE)
  paste0("#issue=", issue_slug(issue), "&q=", enc(q),
         if (nzchar(by)) paste0("&by=", enc(by), "&g=", enc(g)) else "",
         if (identical(view, "all")) "&view=all" else "")
}

# A question with combined answers (for example Excellent or good) can show
# those ("summary") or every answer ("all"), each as one line per answer.
# Other questions already show every answer, so they have no choice.
view_choices <- c("Combined answers" = "summary", "All Response Options" = "all")

# Short margin of error for a table cell, from the codebook text:
# "plus or minus 3.9 points" -> "±3.9"; the combined June 2020 halves have none.
short_moe <- function(x) {
  ifelse(grepl("^not listed", x),
         paste0("Not listed (halves: ", gsub("plus or minus ([0-9.]+)( points)?", "\u00b1\\1",
                                              sub(".*\\((.*) for each half\\)$", "\\1", x)), ")"),
         sub("^plus or minus ([0-9.]+) points.*$", "\u00b1\\1", x))
}

# Issue Ratings: the "Results and margins of error by poll" section is a
# table with a row per poll (the wording is under the graph's title): each answer (Not sure is left
# out, at Aditi's request), the number asked and the margin of error. It
# follows the filter; margins of error are only published for all voters.
ratings_table <- function(ch) {
  answers <- setdiff(strsplit(ch$q$categories, "|", fixed = TRUE)[[1]], "Not sure")
  res <- trend_results[trend_results$issue == ch$q$issue & trend_results$series_id == ch$q$series_id &
                       trend_results$view == "all" & trend_results$filter == ch$filter_by &
                       trend_results$group == ch$group, ]
  polls <- ch$polls
  cell <- function(w, a) {
    v <- res$percent[res$wave_code == w & res$category == a]
    if (length(v) == 0 || is.na(v)) "Hidden" else paste0(v, "%")
  }
  rows <- lapply(seq_len(nrow(polls)), function(i) {
    w <- polls$wave_code[i]
    n <- res$n_asked[res$wave_code == w][1]
    tags$tr(
      tags$th(scope = "row", polls$wave_name[i]),
      lapply(answers, function(a) tags$td(class = "num", cell(w, a))),
      tags$td(class = "num", if (is.na(n)) "" else format(n, big.mark = ",")),
      tags$td(if (nzchar(ch$filter_by)) "Not published" else short_moe(polls$moe_text[i])))
  })
  tagList(
    h3(class = "trend-h3", paste("Results by poll:", ch$label)),
    div(class = "trend-table-wrap", tags$table(class = "trend-table",
      tags$thead(tags$tr(tags$th(scope = "col", "Poll"),
                         lapply(answers, function(a) tags$th(scope = "col", class = "num", a)),
                         tags$th(scope = "col", class = "num", "Number asked"),
                         tags$th(scope = "col", "MoE"))),
      tags$tbody(rows))),
    p(class = "trend-note",
      if ("Not sure" %in% strsplit(ch$q$categories, "|", fixed = TRUE)[[1]])
        "Not sure is not shown, so a row may not add up to 100 percent.",
      "MoE is the margin of error, in percentage points, for all voters; the poll does",
      "not publish margins of error for groups.",
      if (any(grepl("part of the sample", polls$moe_text)))
        "Some polls asked this question of only part of the sample; the number asked shows how many.")
  )
}

# The copy-link button's script. On Posit Connect Cloud the address bar holds
# a temporary "/_w_<id>/" part for one running copy of the app; the link
# leaves it out, so it is the app's permanent address plus the view. If the
# browser blocks the clipboard, the link is shown in a box to copy by hand.
copy_link_js <- "
function copyTrendLink(b) {
  var path = location.pathname.replace(/\\/_w_[0-9a-f]+\\/?$/, '/');
  var link = location.origin + path + location.search + location.hash;
  var done = function () {
    b.classList.add('copied');
    setTimeout(function () { b.classList.remove('copied'); }, 2000);
  };
  var fallback = function () { window.prompt('Copy this link to the graph:', link); };
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(link).then(done, fallback);
  } else { fallback(); }
}"

# Bar graphs: the axis labels and the numbers on the bars grow with the
# graph's width (Aditi, December 18, 2026: about 1.5 times the old 13 px on a
# computer; twice and 1.75 times were too large). Size = width / bar_font_divisor, kept
# between bar_font_min and bar_font_max, so a usual computer window (graph
# about 585 px wide) gets 20 px, a wide screen at most 22 px and a phone 16 px.
# It is set again whenever the graph's width changes (a resized window, a
# phone turned, a tab first shown). The margins grow to fit (automargin).
bar_font_min <- 16
bar_font_max <- 22
bar_font_divisor <- 29
bar_font_js <- sprintf("
// Labels under the bars are always straight. A long label is wrapped to its
// bars' width; if that takes many lines, or a word is too wide, the labels get
// smaller (not under 10 px). The graph grows taller to make room for the lines.
// If a word is still too wide (many bars on a phone), the graph gets wider than
// the screen and scrolls sideways (.bar-scroll), with a note saying so.
function slupollWrapLabel(text, width, measure) {
  var lines = [], line = '', wide = 0;
  text.split(/\\s+/).forEach(function (word) {
    wide = Math.max(wide, measure(word));
    if (line && measure(line + ' ' + word) <= width) { line += ' ' + word; return; }
    if (line) lines.push(line);
    line = word;
  });
  if (line) lines.push(line);
  return {lines: lines, wide: wide};
}
function slupollFitLabels(labels, width, size, family) {
  var ctx = document.createElement('canvas').getContext('2d'), out;
  for (var f = size; f >= Math.min(size, 10); f--) {
    ctx.font = f + 'px ' + family;
    var measure = function (x) { return ctx.measureText(x).width; };
    var w = labels.map(function (l) { return slupollWrapLabel(l, width, measure); });
    var n = Math.max.apply(null, w.map(function (x) { return x.lines.length; }));
    var word = Math.max.apply(null, w.map(function (x) { return x.wide; }));
    out = {size: f, lines: n, word: word, fits: word <= width, text: w.map(function (x) { return x.lines.join('<br>'); })};
    if (out.fits && (n <= 4 || f <= 13)) break;
  }
  return out;
}
function slupollScaleBarFonts(el) {
  el._slupollFont = null;   // a new graph in the same place is sized afresh
  var apply = function () {
    // The room there is: the scroll box's width (the graph itself may be wider).
    var box = el.parentElement, w = box ? box.clientWidth : 0;
    if (!w || !window.Plotly || !el.data || !el._fullLayout) return;
    if (!el._slupollBaseH) el._slupollBaseH = el.clientHeight || 380;
    // The text size menu (app.R) scales these: 1 at 16 px text.
    var k = window.slupollBarScale ? window.slupollBarScale() : 1;
    var key = w + '/' + k;
    if (el._slupollFont === key) return;
    el._slupollFont = key;
    var s = Math.round(k * Math.max(%d, Math.min(%d, w / %d)));
    var bars = [];
    for (var i = 0; i < el.data.length; i++) if (el.data[i].type === 'bar') bars.push(i);
    var cats = (el._fullLayout.xaxis._categories || []).slice();
    var at = cats.map(function (c, i) { return i; });
    el.style.width = '100%%';
    // First the sizes, with no labels under the bars, to learn how much width
    // the bars get; then the labels, fitted to it.
    Plotly.relayout(el, {'width': w, 'xaxis.tickangle': 0, 'xaxis.tickmode': 'array', 'xaxis.tickvals': at,
                         'xaxis.ticktext': cats.map(function () { return ' '; }),
                         'yaxis.tickfont.size': s, 'margin.t': Math.round(s * 1.3)}).then(function () {
      if (el._slupollFont !== key || !el._fullLayout) return;
      var fl = el._fullLayout, slot = fl.xaxis._length / Math.max(cats.length, 1);
      var labels = cats.map(function (c) { return String(c).replace(/<br>/g, ' '); });
      var fit = labels.length ? slupollFitLabels(labels, slot - 4, s, fl.font.family)
                              : {size: s, lines: 1, text: [], fits: true};
      var wide = w;
      if (!fit.fits) {
        slot = Math.ceil(fit.word * 12 / fit.size) + 6;   // the longest word at 12 px
        wide = w + Math.ceil(slot * cats.length - fl.xaxis._length);
        fit = slupollFitLabels(labels, slot - 4, Math.min(s, 12), fl.font.family);
      }
      el.style.width = wide > w ? wide + 'px' : '100%%';
      var hint = box.nextElementSibling;
      if (hint && hint.classList.contains('bar-scroll-note')) hint.style.display = wide > w ? '' : 'none';
      // A number on a bar is also kept narrower than its bar (about 1.7 times
      // its size for \"34%%\"), so side-by-side bars do not run into each other.
      var t = s;
      if (cats.length && bars.length) {
        var bar = slot * (1 - (fl.bargap || 0)) / bars.length * (1 - (fl.bargroupgap || 0));
        t = Math.max(Math.round(11 * Math.min(k, 1)), Math.min(s, Math.floor(bar / 1.7)));
      }
      var h = el._slupollBaseH + Math.round(Math.max(0, fit.lines - 2) * fit.size * 1.3);
      el.style.height = h + 'px';
      if (bars.length) Plotly.restyle(el, {'textfont.size': t}, bars);
      // uniformtext: every number on a bar the same size (plotly would otherwise
      // shrink a number wider than its bar).
      Plotly.relayout(el, {'width': wide, 'height': h, 'margin.b': Math.round(fit.lines * fit.size * 1.3) + 14,
                           'xaxis.tickfont.size': fit.size, 'xaxis.ticktext': fit.text,
                           'uniformtext.minsize': t, 'uniformtext.mode': 'show'});
    });
  };
  el._slupollApply = apply;
  apply();
  // Labels are measured again once the page's font has loaded.
  if (document.fonts && document.fonts.status !== 'loaded')
    document.fonts.ready.then(function () { el._slupollFont = null; if (el._slupollApply === apply) apply(); });
  if (window.ResizeObserver && el.parentElement && !el._slupollObserver) {
    el._slupollObserver = new ResizeObserver(function () { if (el._slupollApply) el._slupollApply(); });
    el._slupollObserver.observe(el.parentElement);
  }
}", bar_font_min, bar_font_max, bar_font_divisor)
# Use on a finished bar graph widget.
# The box a graph sits in: a bar graph wider than the screen scrolls in it.
graph_box <- function(graph) tagList(
  div(class = "bar-scroll", style = "overflow-x: auto; width: 100%;", graph),
  p(class = "trend-note bar-scroll-note", style = "display: none;", "Scroll the graph sideways to see every bar."))
scale_bar_fonts <- function(widget) htmlwidgets::onRender(widget, "function(el) { slupollScaleBarFonts(el); }")

# Line graphs have 13 px labels at 16 px text, and follow the text size menu
# (app.R; Aditi, December 22, 2026): axis labels, the numbers by the dots
# and the hover box are 13 px times slupollLineScale().
line_font_js <- "
function slupollScaleLineFonts(el) {
  el._slupollFont = null;
  // This place may have held a bar graph, sized by slupollScaleBarFonts().
  if (el._slupollBaseH) {
    el.style.height = el._slupollBaseH + 'px'; el.style.width = '100%';
    var hint = el.parentElement.nextElementSibling;
    if (hint && hint.classList.contains('bar-scroll-note')) hint.style.display = 'none';
    if (window.Plotly) Plotly.relayout(el, {'width': null, 'height': null, 'autosize': true});
  }
  var xa = el.layout && el.layout.xaxis;
  var years = xa && xa.ticktext ? [].concat(xa.ticktext) : null;
  var apply = function () {
    if (!window.Plotly || !el.layout || !el._fullLayout) return;
    var s = Math.round(13 * (window.slupollLineScale ? window.slupollLineScale() : 1));
    var w = el.clientWidth;
    // On a phone, larger numbers would run into the axis.
    if (w < 450) s = Math.min(s, 14);
    var key = s + '/' + w;
    if (!w || el._slupollFont === key) return;
    el._slupollFont = key;
    // Larger labels get larger margins (44, 40 and 36 px at 13 px).
    var m = Math.max(1, s / 13), l = Math.round(44 * m), r = Math.round(40 * m), b = Math.round(36 * m);
    var u = {'font.size': s, 'xaxis.tickfont.size': s, 'yaxis.tickfont.size': s,
             'hoverlabel.font.size': s, 'margin.l': l, 'margin.r': r, 'margin.b': b,
             'margin.t': Math.round(10 * m)};
    // Years stay straight; where they would touch, every second (or third) one is named.
    if (years) {
      var fl = el._fullLayout, range = fl.xaxis.range.map(function (d) { return +new Date(d); });
      var ctx = document.createElement('canvas').getContext('2d');
      ctx.font = s + 'px ' + fl.font.family;
      var year = (w - l - r) * 31557600000 / (range[1] - range[0]);
      var step = Math.max(1, Math.ceil((ctx.measureText('2026').width + 4) / year));
      u['xaxis.tickangle'] = 0;
      u['xaxis.ticktext'] = years.map(function (y, i) { return i % step ? '' : y; });
    }
    // Numbers by the dots: spread apart again for their size, as
    // spread_labels() does in R.
    var anns = el.layout.annotations || [], sets = {};
    var ya = el._fullLayout.yaxis.range;
    var gap = s * 16 / 13 * (ya[1] - ya[0]) / Math.max(el.clientHeight - b - 10 * m, 100);
    anns.forEach(function (a, i) {
      u['annotations[' + i + '].font.size'] = s;
      if (a.name === undefined || a.name === '' || isNaN(+a.name)) return;
      var k = a.x + ' ' + a.xanchor;
      (sets[k] = sets[k] || []).push({i: i, y: +a.name});
    });
    Object.keys(sets).forEach(function (k) {
      var groups = sets[k].sort(function (p, q) { return p.y - q.y; }).map(function (d) { return [d]; });
      var start = function (g) {
        var mid = g.reduce(function (t, d) { return t + d.y; }, 0) / g.length, h = (g.length - 1) * gap;
        return Math.min(Math.max(mid - h / 2, Math.max(ya[0], 0)), ya[1] - h);
      };
      for (var j = 0; j < groups.length - 1; ) {
        if (start(groups[j]) + groups[j].length * gap > start(groups[j + 1]) + 1e-9) {
          groups.splice(j, 2, groups[j].concat(groups[j + 1])); j = 0;
        } else j++;
      }
      groups.forEach(function (g) {
        g.forEach(function (d, n) { u['annotations[' + d.i + '].y'] = start(g) + n * gap; });
      });
    });
    Plotly.relayout(el, u);
  };
  el._slupollApply = apply;
  apply();
  if (window.ResizeObserver && el.parentElement && !el._slupollObserver) {
    el._slupollObserver = new ResizeObserver(function () { if (el._slupollApply) el._slupollApply(); });
    el._slupollObserver.observe(el.parentElement);
  }
}"
scale_line_fonts <- function(widget) htmlwidgets::onRender(widget, "function(el) { slupollScaleLineFonts(el); }")

# Wording on every tab (Aditi, December 18, 2026): the Filter by menu's
# label, and how a group set is named on the page. The sets keep their own
# names in the data and in shared links (by=Community%20type still works).
filter_by_label <- "Filter by Partisanship and Demographic Groups"
set_display <- function(x) ifelse(x == "Community type", "Urban, Suburban, Rural", x)
set_choices <- function(sets) setNames(sets, set_display(sets))

# Line graph labels (Aditi, December 18, 2026: labels at the same poll ran
# over each other). The numbers are drawn as annotations, not as text on the
# lines, so they can be moved: labels at the same poll and on the same side
# that would overlap are spread apart, as little as possible, and each stays
# as close to its own dot as it can. `gap` is the space one label needs, in
# the y axis's units (line_label_gap()).
line_label_gap <- function(y_range, height, px = 16) {
  # The plot area is the graph's height less about 46 px of margins.
  px * diff(y_range) / max(height - 46, 100)
}
spread_labels <- function(y, gap, lo = -Inf, hi = Inf) {
  o <- order(y); ys <- y[o]
  # Clusters of labels too close together; each cluster is centred on its
  # labels' own positions, and clusters that then touch are joined.
  cl <- lapply(seq_along(ys), function(i) i)
  pos <- function(k) {
    m <- cl[[k]]; start <- mean(ys[m]) - (length(m) - 1) * gap / 2
    start <- min(max(start, lo), hi - (length(m) - 1) * gap)
    start + (seq_along(m) - 1) * gap
  }
  repeat {
    joined <- FALSE
    k <- 1
    while (k < length(cl)) {
      if (max(pos(k)) + gap > min(pos(k + 1)) + 1e-9) {
        cl[[k]] <- c(cl[[k]], cl[[k + 1]]); cl[[k + 1]] <- NULL; joined <- TRUE
      } else k <- k + 1
    }
    if (!joined) break
  }
  out <- unlist(lapply(seq_along(cl), pos))
  res <- numeric(length(y)); res[o] <- out; res
}
# x, y, text: one entry per label; side: "left" or "right" of its dot.
line_label_annotations <- function(x, y, text, side, gap, lo = -Inf, hi = Inf) {
  if (!length(x)) return(list())
  key <- paste(as.character(x), side)
  y_new <- y
  for (k in unique(key)) {
    i <- which(key == k)
    y_new[i] <- spread_labels(y[i], gap, lo, hi)
  }
  lapply(seq_along(x), function(i) list(
    x = x[i], y = y_new[i], text = text[i], showarrow = FALSE,
    xanchor = if (side[i] == "left") "right" else "left",
    xshift = if (side[i] == "left") -8 else 8,
    # The dot's own height, so slupollScaleLineFonts() can space the labels
    # again when their size changes.
    name = as.character(y[i]),
    font = list(size = 13, color = "#1a1a1a")))
}

# A small chain-link icon (drawn inline, no icon package).
link_icon <- paste0(
  '<svg aria-hidden="true" width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" ',
  'stroke-width="2" stroke-linecap="round" stroke-linejoin="round">',
  '<path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/>',
  '<path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/></svg>')

# How the question was asked, shown under each graph's title: the wording
# (each poll's own when it changed between polls) and the answer options.
wording_block <- function(ch) {
  w <- ch$polls$wording
  same <- length(unique(tolower(gsub("[^A-Za-z0-9]", "", w)))) == 1
  answers <- strsplit(ch$q$categories, "|", fixed = TRUE)[[1]]
  div(class = "trend-wording",
    if (same) p(tags$b("Question: "), w[length(w)])
    else tagList(p(tags$b("Question"), " (the wording changed slightly between polls):"),
                 tags$ul(lapply(seq_along(w), function(i)
                   tags$li(tags$b(paste0(ch$polls$wave_name[i], ": ")), w[i])))),
    p(tags$b("Answer options: "), paste(answers, collapse = ", ")))
}

# How a group is named on the page: "Democrats (party)"; a yes or no group
# as "Children under 18: Yes"; a group that already says what it is
# ("Has kids in school") on its own.
group_label <- function(filter_by, group) {
  if (!nzchar(filter_by)) "All voters"
  else if (filter_by == "Community type") group
  else if (group %in% c("Yes", "No")) sprintf("%s: %s", filter_by, group)
  else if (grepl(tolower(filter_by), tolower(group), fixed = TRUE)) group
  else sprintf("%s (%s)", group, tolower(filter_by))
}

list_and <- function(x) {
  if (length(x) < 3) paste(x, collapse = " and ")
  else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

# ---- UI -----------------------------------------------------------------------

issue_trends_ui <- function(id, tab) {
  ns <- NS(id)
  issues <- issues_in_tab(tab)
  # With one issue in the tab there is nothing to choose, so the menu is hidden.
  issue_menu <- selectInput(ns("issue"), issue_menu_label(tab), choices = issues, width = "100%")
  if (length(issues) == 1) issue_menu <- div(style = "display:none", issue_menu)
  tagList(
    # The copy-link and bar-font scripts, added once to the page however many tabs use them.
    singleton(tags$head(tags$script(HTML(copy_link_js)))),
    singleton(tags$head(tags$script(HTML(bar_font_js)))),
    singleton(tags$head(tags$script(HTML(line_font_js)))),
    p(class = "intro",
      # Aditi's wording, December 18, 2026.
      "Filter by a group set below. On line graphs, dots sit at the date each poll was in",
      "the field. Gaps between dots then reflect the real time between polls.",
      "Hover over or tap a bar or dot for date details."),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(4, 8)),
      card(class = "trend-controls", card_body(
        issue_menu,
        radioButtons(ns("question"), question_menu_label(tab), choices = questions_for(issues[1]),
                     width = "100%"),
        tags$hr(),
        div(class = "filter-row", selectInput(ns("filter_by"), filter_by_label,
                    choices = c("No filter (all voters)" = "none", set_choices(trend_filters)), width = "100%"),
          actionButton(ns("reset"), "Reset", class = "btn-sm btn-outline-secondary filter-reset")),
        conditionalPanel("input.filter_by !== 'none'", ns = ns,
          selectInput(ns("group"), "Group", choices = NULL, width = "100%")),
        p(class = "trend-hint",
          "One filter at a time: the poll has about 900 respondents,",
          "so groups within groups get too small.")
      )),
      card(class = "trend-graph", card_body(
        # A small link icon in the top right corner. It copies a link to the
        # current view (the address bar always holds the view after "#");
        # "Copied" shows beside it for two seconds.
        tags$button(type = "button", class = "btn trend-copy",
          title = "Copy a link to this graph", `aria-label` = "Copy a link to this graph",
          onclick = "copyTrendLink(this)",
          HTML(link_icon), span(class = "trend-copied", "Copied")),
        uiOutput(ns("header")),
        conditionalPanel("output.has_combined", ns = ns,
          radioButtons(ns("view"), NULL, inline = TRUE, choices = view_choices)),
        graph_box(plotlyOutput(ns("plot"), height = "380px")),
        uiOutput(ns("notes")),
        tags$details(class = "trend-details",
          tags$summary(if (tab %in% ratings_tabs) "Results and margins of error by poll"
                       else "Margins of error by poll"),
          uiOutput(ns("wording"))),
        # Issue Ratings and Approval Ratings already have a table of every
        # answer by poll in the section above, so they have no Numbers section
        # (Aditi, December 3, 2026). Policy Trends keeps it: it is the only place
        # its exact numbers are written out, for anyone who cannot hover over the graph.
        if (!tab %in% ratings_tabs)
          tags$details(class = "trend-details",
            tags$summary("Numbers"),
            tableOutput(ns("numbers")))
      ))
    ),
    tags$footer(class = "app-footer",
      "How these are calculated: percentages are weighted and include everyone who was",
      "asked the question, including people who answered Not sure. Groups follow the poll's",
      "standard definitions; people who did not give an answer for a filter (for example a",
      "party other than the three listed) are counted in all voters only. A point is hidden",
      sprintf("when fewer than %d people in the group were asked.", min_n_shown),
      "The small marks along the bottom of each graph show when every poll was taken.")
  )
}

# ---- Server -------------------------------------------------------------------

# `active` is TRUE while this tab is showing; the link in the address bar
# only follows this tab then. `open` is a reactive that, when it changes,
# opens list(issue, q) on this tab (from "Full results" on Question Search).
issue_trends_server <- function(id, tab, active = reactive(TRUE), open = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    tab_issues <- issues_in_tab(tab)

    # ---- Opening a link to a view -------------------------------------------
    # The link's question and group are applied once the menus have caught up
    # (choosing an issue resets the question list, and a filter its groups).
    pending <- reactiveValues(q = NULL, g = NULL, view = NULL)
    link_read <- reactiveVal(FALSE)
    observeEvent(session$clientData$url_hash, {
      # Only a link to one of this tab's issues applies here.
      link <- read_trend_link(session$clientData$url_hash, tab_issues)
      if (!is.null(link)) {
        pending$q <- link$q
        pending$g <- link$g
        pending$view <- if (link$view %in% view_choices) link$view else NULL
        if (identical(link$issue, input$issue)) {
          if (link$q %in% questions_for(link$issue)) updateRadioButtons(session, "question", selected = link$q)
          pending$q <- NULL
        } else {
          updateSelectInput(session, "issue", selected = link$issue)
        }
        if (link$by %in% trend_filters) updateSelectInput(session, "filter_by", selected = link$by)
      }
      link_read(TRUE)
    }, once = TRUE)

    # Opening a question from another tab: as for a link, the question is
    # chosen once the issue's question list has caught up.
    observeEvent(open(), {
      o <- open()
      if (!o$issue %in% tab_issues) return()
      # Back to all voters, as on Questions by Poll.
      updateSelectInput(session, "filter_by", selected = "none")
      if (identical(o$issue, input$issue)) {
        updateRadioButtons(session, "question", selected = o$q)
      } else {
        pending$q <- o$q
        updateSelectInput(session, "issue", selected = o$issue)
      }
    })

    # A new issue lists its own questions.
    observeEvent(input$issue, {
      ch <- questions_for(input$issue)
      sel <- if (!is.null(pending$q) && pending$q %in% ch) pending$q else ch[1]
      pending$q <- NULL
      updateRadioButtons(session, "question", choices = ch, selected = sel)
    }, ignoreInit = TRUE)

    # Reset (beside Filter by): all voters and the combined view (Steve, D36).
    observeEvent(input$reset, { updateSelectInput(session, "filter_by", selected = "none")
                                updateRadioButtons(session, "view", selected = "summary") })

    # A new filter lists its own groups, labeled with the filter's name.
    observeEvent(input$filter_by, {
      if (input$filter_by != "none") {
        g <- trend_groups[trend_groups$filter == input$filter_by, ]
        g <- g$group[order(g$group_order)]
        sel <- if (!is.null(pending$g) && pending$g %in% g) pending$g else g[1]
        pending$g <- NULL
        updateSelectInput(session, "group", label = set_display(input$filter_by), choices = g, selected = sel)
      }
    })

    # ---- Keeping the address bar's link up to date ----------------------------
    observe({
      req(link_read(), active(), input$issue, input$question)
      by <- if (identical(input$filter_by, "none")) "" else input$filter_by %||% ""
      g  <- if (nzchar(by)) req(input$group) else ""
      req(input$question %in% questions_for(input$issue))
      q <- trend_questions[trend_questions$issue == input$issue &
                           trend_questions$series_id == input$question, ]
      view <- if (nrow(q) == 1 && nzchar(q$categories_combined)) input$view else "summary"
      updateQueryString(trend_link(input$issue, input$question, by, g, view), mode = "replace")
    })

    # A view from a link is applied once; after that the chosen view stays.
    observeEvent(list(input$issue, input$question), {
      req(pending$view)
      updateRadioButtons(session, "view", selected = pending$view)
      pending$view <- NULL
    })
    # The view choice only shows for questions with combined answers.
    output$has_combined <- reactive({
      q <- trend_questions[trend_questions$issue == input$issue &
                           trend_questions$series_id == input$question, ]
      nrow(q) == 1 && nzchar(q$categories_combined)
    })
    outputOptions(output, "has_combined", suspendWhenHidden = FALSE)

    # Everything about the chosen question and group.
    chosen <- reactive({
      req(input$issue, input$question)
      q <- trend_questions[trend_questions$issue == input$issue &
                           trend_questions$series_id == input$question, ]
      req(nrow(q) == 1)   # skip the moment between switching issue and its questions
      filter_by <- if (identical(input$filter_by, "none")) "" else input$filter_by %||% ""
      group <- if (nzchar(filter_by)) input$group else "All voters"
      req(group, nzchar(filter_by) == FALSE ||
                 group %in% trend_groups$group[trend_groups$filter == filter_by])

      polls <- trend_polls[trend_polls$issue == q$issue & trend_polls$series_id == q$series_id, ] |>
        left_join(select(poll_dates, wave_code, field_label, field_mid), by = "wave_code") |>
        arrange(field_mid)
      # "summary" shows the combined answers when the question has them.
      every <- identical(input$view, "all") && nzchar(q$categories_combined)
      data_view <- if (nzchar(q$categories_combined) && !every) "combined" else "all"
      res <- trend_results[trend_results$issue == q$issue & trend_results$series_id == q$series_id &
                           trend_results$view == data_view &
                           trend_results$filter == filter_by & trend_results$group == group, ]
      cats <- strsplit(if (data_view == "combined") q$categories_combined else q$categories,
                       "|", fixed = TRUE)[[1]]
      list(q = q, polls = polls, res = res, cats = cats, every = every,
           filter_by = filter_by, group = group,
           # Lines need at least a few polls; otherwise bars.
           chart = if (nrow(polls) < min_polls_for_lines) "bars" else "lines",
           colors = if (every) ordered_colors(cats) else color_for(cats),
           label = group_label(filter_by, group))
    })

    # One row per poll: number asked and the percent for each answer.
    by_poll <- reactive({
      ch <- chosen()
      out <- ch$polls[c("wave_code", "wave_name", "field_label", "field_mid")]
      out$n_asked <- ch$res$n_asked[match(out$wave_code, ch$res$wave_code)]
      for (cat in ch$cats) {
        r <- ch$res[ch$res$category == cat, ]
        out[[cat]] <- r$percent[match(out$wave_code, r$wave_code)]
      }
      out
    })

    output$header <- renderUI({
      ch <- chosen()
      waves <- ch$polls$wave_name
      asked <- if (length(waves) == 1) paste("Asked in 1 poll:", waves)
               else if (length(waves) <= 4) sprintf("Asked in %d polls: %s", length(waves), list_and(waves))
               else sprintf("Asked in %d polls, %s to %s", length(waves), waves[1], waves[length(waves)])
      cols <- ch$colors
      tagList(
        h2(class = "trend-title", ch$q$title),
        p(class = "trend-showing", paste("Showing:", ch$label)),
        p(class = "trend-asked", asked),
        wording_block(ch),
        div(class = "trend-legend",
          lapply(ch$cats, function(cat) span(tags$i(class = if (ch$chart != "lines") "box",
                                                    style = paste0("background:", cols[[cat]])), cat)))
      )
    })

    output$plot <- renderPlotly({
      ch <- chosen(); d <- by_poll()
      cols <- ch$colors
      n_polls <- nrow(d)

      # The hover box for a poll lists every answer, so it is the same on each line.
      hover <- vapply(seq_len(n_polls), function(i) {
        vals <- vapply(ch$cats, function(cat) {
          v <- d[[cat]][i]; sprintf("%s: %s", cat, if (is.na(v)) "hidden" else paste0(v, "%"))
        }, "")
        paste0("<b>", d$wave_name[i], " poll</b><br>", d$field_label[i], "<br>", ch$label, "<br>",
               paste(vals, collapse = "<br>"), "<br>",
               format(d$n_asked[i], big.mark = ","), " asked")
      }, "")
      base_layout <- function(p, ...) {
        layout(p,
          font = list(family = "Archivo Narrow, Arial Narrow, Arial, sans-serif", size = 13),
          margin = list(l = 44, r = 40, t = 10, b = 36),
          hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#C8C9C7",
                            font = list(color = "#1a1a1a", size = 13)),
          yaxis = list(range = c(-2, 104), tickvals = c(0, 25, 50, 75, 100), ticksuffix = "%",
                       gridcolor = "#e6e6e6", zeroline = FALSE, fixedrange = TRUE, title = ""),
          ...) |>
          config(displayModeBar = FALSE, responsive = TRUE)
      }
      # Bars are one per poll, in time order, labeled with the poll's name.
      poll_axis <- list(type = "category", categoryorder = "array", categoryarray = d$wave_name,
                        fixedrange = TRUE, title = "", tickfont = list(size = 13))

      if (ch$chart == "bars") {
        # One or two polls: grouped bars, one per answer.
        p <- plot_ly()
        for (cat in ch$cats) {
          y <- d[[cat]]
          p <- add_trace(p, x = d$wave_name, y = y, type = "bar", name = cat, showlegend = FALSE,
                         marker = list(color = cols[[cat]]),
                         text = ifelse(is.na(y), "", paste0(y, "%")), textposition = "outside",
                         cliponaxis = FALSE, textfont = list(size = 13, color = "#1a1a1a"),
                         hovertext = hover, hoverinfo = "text")
        }
        b <- plotly_build(base_layout(p, barmode = "group", bargap = 0.35,
                                      hovermode = "closest", xaxis = poll_axis))
        # Larger labels need room: the axes make their own margins. bargroupgap
        # is set after the build, so plotly for R does not warn about it.
        b$x$layout$bargroupgap <- 0.08
        b$x$layout$xaxis$automargin <- FALSE   # slupollScaleBarFonts() sets it
        b$x$layout$yaxis$automargin <- TRUE
        b$preRenderHook <- NULL
        return(scale_bar_fonts(b))
      }

      p <- plot_ly()
      # A small mark at the bottom for every poll, so the uneven gaps are visible.
      p <- add_trace(p, x = poll_dates$field_mid, y = rep(1, nrow(poll_dates)),
                     type = "scatter", mode = "markers", hoverinfo = "skip", showlegend = FALSE,
                     marker = list(symbol = "line-ns-open", size = 8, color = "#b5b6b4",
                                   line = list(width = 1.5, color = "#b5b6b4")))
      brk <- breaks_after(d$wave_code)
      lab <- list()
      for (cat in ch$cats) {
        y <- d[[cat]]
        shown <- which(!is.na(y))
        labelled <- if (n_polls <= max_all_labels) shown else unique(c(shown[1], shown[length(shown)]))
        # The first poll's label goes on the left, so it never sits on its line.
        lab[[cat]] <- data.frame(x = d$field_mid[labelled], y = y[labelled],
                                 text = paste0(y[labelled], "%"),
                                 side = ifelse(n_polls > 1 & labelled == 1, "left", "right"))
        p <- add_trace(p, x = with_breaks(d$field_mid, brk, d$field_mid[1]), y = with_breaks(y, brk, NA),
                       type = "scatter", mode = "lines+markers",
                       name = cat, showlegend = FALSE, connectgaps = FALSE,
                       line = list(color = cols[[cat]], width = 2.5),
                       marker = list(color = cols[[cat]], size = 10,
                                     line = list(color = "#ffffff", width = 1.5)),
                       cliponaxis = FALSE,
                       hovertext = with_breaks(hover, brk, ""), hoverinfo = "text")
      }
      lab <- do.call(rbind, lab)
      p <- layout(p, annotations = line_label_annotations(
        lab$x, lab$y, lab$text, lab$side,
        gap = line_label_gap(c(-2, 104), 380), lo = 0, hi = 100))
      # An evenly spaced timeline, one gridline per year. It starts a few
      # months before the first poll to leave room for labels. On Approval
      # Ratings it spans the question's own polls instead, from the year
      # before its first poll to the year after its last (Aditi, December 22,
      # 2026): Governor Kehoe, asked 2025 to 2026, runs 2024 to 2027.
      if (tab == "Approval Ratings") {
        yrs <- as.integer(format(range(d$field_mid), "%Y")) + c(-1L, 1L)
        x_range <- sprintf("%d-01-01", yrs)
        tick_yrs <- yrs[1]:yrs[2]
      } else {
        x_range <- c("2019-07-01", "2027-01-01")
        tick_yrs <- 2020:2026
      }
      scale_line_fonts(base_layout(p, hovermode = "closest",
        xaxis = list(type = "date", range = x_range,
                     tickmode = "array", tickvals = paste0(tick_yrs, "-01-01"),
                     ticktext = as.character(tick_yrs), ticklabelmode = "period",
                     showgrid = TRUE, gridcolor = "#eeeeee",
                     zeroline = FALSE, fixedrange = TRUE, title = "")))
    })

    output$notes <- renderUI({
      ch <- chosen(); d <- by_poll()
      hidden <- d[rowSums(!is.na(d[ch$cats])) == 0, ]
      # No one in the group: the poll did not ask about it (for example
      # children under 18 before August 2023), the question and the group's
      # question went to different halves of the sample, or its answers are
      # not used (kids in school in February 2025).
      none  <- hidden[is.na(hidden$n_asked) | hidden$n_asked == 0, ]
      small <- hidden[!(is.na(hidden$n_asked) | hidden$n_asked == 0), ]
      notes <- c(
        if (nrow(small)) sprintf("Not shown because fewer than %d people in this group were asked: %s.",
                                 min_n_shown, list_and(sprintf("%s (%d asked)", small$wave_name, small$n_asked))),
        if (nrow(none)) paste0(sprintf("No results for this group in %s: no one in it was asked this question there.",
                                       list_and(none$wave_name)),
                               if ("STLU0013" %in% none$wave_code && identical(ch$filter_by, "Kids in school"))
                                 " The February 2025 answers about kids in school look wrong, so they are not used." else ""),
        if (!ch$every) ch$q$collapse_note, ch$q$pooled_note, ch$q$partial_note,
        if (ch$chart != "lines") "Polls are in time order; the space between them does not show the time between polls.",
        if (ch$chart == "lines" && any(breaks_after(d$wave_code)))
          paste0("The line is broken where this question was not asked: ", list_and(break_spans(d$wave_code)), "."))
      notes <- notes[!is.na(notes) & nzchar(notes)]
      tagList(lapply(notes, function(n) p(class = "trend-note", n)))
    })

    output$wording <- renderUI({
      ch <- chosen()
      if (tab %in% ratings_tabs) return(ratings_table(ch))
      tagList(
        tags$ul(class = "trend-moe", lapply(seq_len(nrow(ch$polls)), function(i) {
          tags$li(tags$b(paste0(ch$polls$wave_name[i], ": ")), ch$polls$moe_text[i], " ",
                  span(class = "qid", ch$polls$question_id[i]))
        })),
        p(class = "trend-note",
          "These margins of error are for all voters. They are larger for groups,",
          "and the poll does not publish them for groups.")
      )
    })

    output$numbers <- renderTable({
      ch <- chosen(); d <- by_poll()
      out <- data.frame(Poll = d$wave_name, check.names = FALSE)
      for (cat in ch$cats) out[[cat]] <- ifelse(is.na(d[[cat]]), "Hidden", paste0(d[[cat]], "%"))
      out$Asked <- format(d$n_asked, big.mark = ",")
      names(out)[1] <- ch$label
      out
    }, striped = FALSE, spacing = "xs", align = "l")
  })
}
