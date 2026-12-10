# ============================================================================
#  Tobacco Policy DST  -  app.R
# ============================================================================
#  FILES IN THIS APP
#    app.R        the app itself: layout and logic (this file)
#    content.R    ALL wording, plus the policies and criteria  <- edit this for language changes
#    www/         styles.css          original page styles (colors, sidebar, cards)
#                 components.css      print window, pop-ups, progress wheel, buttons
#                 scoring.css         Scoring-page tabs and cards
#                 one-page-summary.css  the printable one-page sheet
#                 pitt_logo.png       sidebar logo
#    scores_data.xlsx (optional)  prefilled ratings
#
#  FINDING YOUR WAY AROUND THIS FILE (search for the tag, e.g.  [S4]  )
#    [S1]  Your wording and data      loads content.R
#    [S2]  Colors and scoring model   the weighted-sum math
#    [S3]  Small building blocks      headings, Ranking-page buttons
#    [S4]  One-page summary sheet     builds the printable sheet
#    [S5]  Scoring-page cards         one card per criterion
#    [S6]  Glossary and weight helpers
#    [S7]  Reading the scores file
#    [S8]  The steps                  order of the pages
#    [S9]  Browser scripts            print window, pop-ups, tabs
#    [S10] The page frame (UI)        loads styles, scripts, sidebar
#    [S11] The server                 behaviour, then one block per page
#
#  QUICK GUIDE
#    Change a sentence or label ......... content.R  (the TXT list, grouped by page)
#    Change a policy or criterion ....... content.R  (policies / criteria)
#    Rename a criteria group ............ content.R  (CAT)
#    Change how something looks ......... www/*.css
#    Change how scores are calculated ... [S2] in this file
# ============================================================================

library(shiny)
library(bslib)
library(readxl)
library(writexl)
library(bsicons)

# Explicitly map the www/ folder (styles.css, pitt_logo.png) to the "www/"
# URL path. Shiny does this automatically when an app is launched via the
# "Run App" button or shiny::runApp("folder"), but NOT when the script is
# just Source'd -- that mode has no way to know where the app's own folder
# is, so www/ silently fails to load. This line removes that dependency:
# it works either way, as long as the R session's working directory is set
# to the folder containing this app.R (and its www/ subfolder) when the
# script runs.
#
# Wrapped in tryCatch so a missing/misplaced www/ folder produces an
# unstyled-but-working app plus a clear console message, instead of an
# error that kills the app before it can even draw the first page. If you
# see the warning below, run getwd() in the console and confirm it matches
# the folder containing this app.R and its www/ subfolder.
tryCatch(
  addResourcePath("www", "www"),
  error = function(e) {
    warning(
      "Couldn't find the www/ folder (styles.css, pitt_logo.png) at the current ",
      "working directory ('", getwd(), "'). The app will still run, but without ",
      "styling or the logo. Fix: run setwd() to the folder containing app.R and ",
      "www/, or launch via the \"Run App\" button instead of Source.",
      call. = FALSE
    )
  }
)



# ============================================================================
#  SECTION 1 · YOUR WORDING AND DATA  [S1]
#  Every sentence, label, policy and criterion in the tool lives in content.R
#  (next to this file). To change wording, edit content.R - not this file.
# ============================================================================

# content.R defines: TXT (all page text), policies, criteria, CAT (group names),
# score_choices (None/Low/Medium/High), step_labels, intro_timeline, TRANSITION_MSG,
# GLOSSARY, OP_SHORT, OP_CATEGORY_LABEL and SG_GROUP_TEXT.
tryCatch(
  source("content.R", encoding = "UTF-8"),
  error = function(e) stop(
    "Couldn't load content.R (it should sit in the same folder as app.R). ",
    "Working directory is '", getwd(), "'. Original problem: ", conditionMessage(e),
    call. = FALSE
  )
)

# ============================================================================
#  SECTION 2 · COLORS AND THE SCORING MODEL  [S2]
#  Design colors, then the weighted-sum math. Change these only if you mean to
#  change how scores are calculated.
# ============================================================================

## Pitt-branded, colorblind-safe palette: each category gets its own hue
## family (blue / gold / warm red) from the official Pitt brand guide, with
## criteria inside a family ordered light -> dark so they stay distinguishable
## by lightness alone, not just hue (helps under red-green color blindness
## and for low-vision viewers).
crit_colors <- setNames(
  c(
    # Data and evidence -- Pitt blue family
    "#003594",  # data_gap            Pitt Royal Blue
    "#66B2E3",  # other_states        Accent Light Blue
    "#00205B",  # evidence            Secondary Medium Blue (darkest -- flagship criterion)
    "#3A7DC3",  # priority_pop        mid blue (was pale New Sky #DBEEFF, too close to white)
    # Logistical/process -- Pitt gold family
    "#B87333",  # industry_pushback   Secondary Bronze
    "#FFB81C",  # preemption          Pitt Gold
    "#FFE939",  # budget              Accent Golden Haze
    # Expected policy support -- Pitt warm-red family
    "#770538",  # public_support      Accent Merlot
    "#FF5B45",  # branch_support      Accent Infrared
    "#F7911E",  # legislature_support Accent Orange
    "#C45C7E"   # partners_aligned    rose (was pale White Peach #FFDECD, too close to white)
  ),
  criteria$id
)

# One accent color per criteria category (matches the hue family already
# used inside crit_colors), reused for section dividers on the Criteria and
# Weights pages so the grouping reads as color, not just as text.
category_colors <- setNames(
  c("#003594",    # Data and evidence       -- Pitt Royal Blue
    "#C98A00",    # Logistical/process      -- deepened Pitt Gold (legible as text/border)
    "#770538"),   # Expected policy support -- Pitt Merlot
  CAT)            # (the group names themselves live in content.R)

## =========================================================================
## ==========================  SCORING FUNCTION  ===========================
## =========================================================================
## Everything that defines how a policy's score is actually calculated
## lives in this one block: the rating scale, which criteria run backwards,
## the theoretical ceiling, and the pure math itself. Every place elsewhere
## in the app that needs a score -- the Scoring grid, the Results report,
## the boost/drag callouts -- ultimately reads from here; nothing re-derives
## the scoring rules on its own.


# (score_choices - the None/Low/Medium/High labels - is defined in content.R.)
# Same four ratings, plus a genuinely blank option at the front -- used
# only for the Scoring page's dropdowns, so a criterion/policy cell with no
# value in the backend scores file can show blank (prompting someone to
# fill it in) instead of silently defaulting to a guessed rating.
SCORE_GRID_CHOICES <- setNames(c("", unname(score_choices)), c("", names(score_choices)))

# These three criteria run backwards from the rest: a "High" rating on
# industry pushback, preemption, or budgetary impact is a bad sign for a
# policy, not a good one. Scores for these are flipped (raw score 0-3
# becomes 3-raw) before weighting, so "None" contributes the most and
# "High" contributes the least -- everywhere the score is computed from.
REVERSE_CODED <- c("industry_pushback", "preemption", "budget")

# The highest (and, trivially, lowest) a policy could ever score. Because
# every rating runs 0-3 and weights are always normalized to sum to 1, the
# weighted sum can never exceed 3 (every criterion maxed out at once) or
# fall below 0 (every criterion at its worst at once) -- see the
# "Theoretical Best-Worst" proof for the full argument. This is a fixed
# mathematical property of the model, not a tunable setting.
MAX_POSSIBLE <- 3

# effective_score(): applies the reverse-coding flip. Takes a raw 0-3
# rating and whether that criterion is reverse-coded, returns the score
# actually used in the weighted sum. This is the ENTIRE reverse-coding
# mechanism -- the one line every other "is this policy doing well on
# this criterion" judgment in the app ultimately depends on.
effective_score <- function(raw_score, is_reverse) {
  ifelse(is_reverse, 3 - raw_score, raw_score)
}

# compute_scores(): the pure scoring function, with no Shiny/reactive
# dependency -- just plain vectors in, a data.frame out. This is the
# weighted-sum model itself: normalize the weights, flip the reverse-coded
# raw scores into effective scores, multiply, and return both the inputs
# and the result for one policy so callers can explain "why" as well as
# "what".
#   raw_scores   named numeric vector (one 0-3 rating per included
#                criterion id; names = criterion ids)
#   weights_raw  named numeric vector of raw weights (e.g. 0-100 points),
#                same criterion ids as raw_scores, any order
# Returns a data.frame, one row per criterion: raw_score, is_reverse,
# weight_pct (the normalized weight, as a percentage of the included
# total), and weighted_contribution (what that criterion adds to the
# policy's total score, 0-3 scale).
compute_scores <- function(raw_scores, weights_raw) {
  ids <- names(raw_scores)
  weights_raw <- weights_raw[ids]  # align order to raw_scores
  w_norm <- if (sum(weights_raw) > 0) weights_raw / sum(weights_raw) else weights_raw
  is_rev <- ids %in% REVERSE_CODED
  eff <- effective_score(raw_scores, is_rev)
  data.frame(
    criterion_id = ids,
    raw_score = unname(raw_scores),
    is_reverse = is_rev,
    weight_pct = unname(w_norm) * 100,
    weighted_contribution = unname(eff * w_norm),
    stringsAsFactors = FALSE
  )
}
## =========================  END SCORING FUNCTION  ========================
## =========================================================================

# ============================================================================
#  SECTION 3 · SMALL BUILDING BLOCKS  [S3]
#  Reusable pieces: page headings, the Ranking-page buttons, the glossary helper.
# ============================================================================

# Small helper: a heading with a Bootstrap icon in front of it (used on every
# page for quicker visual scanning / a less form-like feel).
page_heading <- function(icon_name, text) {
  div(class = "dst-heading", bs_icon(icon_name), h2(text))
}


# text_lines(): turns a piece of wording from content.R into page content that honors line
# breaks. A web page ignores a plain "\n" (it just shows a space), so each "\n" is turned into a
# real line break here: "\n" = new line, "\n\n" = a blank line between paragraphs.
text_lines <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return(x)
  pieces <- strsplit(x, "\n", fixed = TRUE)[[1]]
  out <- list()
  for (i in seq_along(pieces)) {
    if (i > 1) out[[length(out) + 1]] <- tags$br()
    out[[length(out) + 1]] <- pieces[i]
  }
  out
}

# intro_box(): a boxed paragraph at the top of a page. Wording comes from content.R;
# if the text is empty, nothing is shown.
intro_box <- function(title, text) {
  if (is.null(text) || !nzchar(text)) return(NULL)
  div(class = "page-intro-box",
      if (!is.null(title) && nzchar(title)) div(class = "page-intro-title", bs_icon("info-circle"), title),
      div(class = "page-intro-text", text_lines(text)))
}

# fill(): like sprintf(), but stays quiet if the wording in content.R leaves out some of the
# numbers or names the app offers (for example, you delete "out of a possible %d points").
# Extra values are simply ignored. To pick a specific value, use %2$.2f (the second value) etc.
fill <- function(template, ...) suppressWarnings(sprintf(template, ...))

# ============================================================================
#  SECTION 4 · THE ONE-PAGE SUMMARY SHEET  [S4]
#  Builds the printable sheet. Its wording is in content.R (op_* entries);
#  its look is www/one-page-summary.css.
# ============================================================================

# ---- One-page summary -------------------------------------------------------
# A printable one-page version of the results, laid out like the Figma design.
# It is opened from the Ranking page ("One-page summary" button) in the same
# preview / print window as the full report. Every class name starts with op- so
# its styles (www/one-page-summary.css) can't clash with the rest of the app.
OP_CATEGORY_CLASS <- setNames(c("op-data", "op-process", "op-support"), CAT)

op_icon <- function(kind) {
  switch(kind,
         report = HTML('<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 19V9M10 19V4M16 19v-7M22 19V2"></path><path d="M2 19h22"></path></svg>'),
         check  = HTML('<svg viewBox="0 0 20 20" aria-hidden="true"><path d="m4 10 4 4 8-9"></path></svg>'),
         alert  = HTML('<svg viewBox="0 0 20 20" aria-hidden="true"><path d="M10 3 2.7 16h14.6L10 3Z"></path><path d="M10 7.5v4M10 14h.01"></path></svg>'))
}
op_rank_badge <- function(rank) tags$span(class = paste("op-rank", if (rank == 1) "op-rank-1"), rank)
op_list <- function(items) tags$div(lapply(items, tags$span))
op_join <- function(x) if (length(x) < 2) x else paste0(paste(x[-length(x)], collapse = ", "), TXT$join_and, x[length(x)])

# contrib: the results() table; n_criteria: criteria used; left_out: names of
# policies left out because the state already has them.
op_summary <- function(contrib, n_criteria, left_out) {
  totals <- aggregate(weighted_contribution ~ policy_id, contrib, sum)
  totals$name <- policies$name[match(totals$policy_id, policies$id)]
  totals <- totals[order(-totals$weighted_contribution), ]
  totals$rank <- rank(-round(totals$weighted_contribution, 2), ties.method = "min")
  n <- nrow(totals)
  score <- totals$weighted_contribution
  contrib$category <- criteria$category[match(contrib$criterion_id, criteria$id)]
  
  # ---- headline and lead-in sentence (all generated from the scores) ----
  top <- which(totals$rank == 1)
  gap <- if (n > 1) score[1] - score[2] else NA_real_
  close_call <- length(top) == 1 && n > 1 && gap <= 0.15
  headline <- if (n == 1) {
    fill(TXT$op_only_policy, totals$name[1])
  } else if (length(top) > 1) {
    fill(TXT$op_tied, op_join(totals$name[top]))
  } else if (close_call) {
    fill(TXT$op_ahead_close, totals$name[1])
  } else {
    fill(TXT$op_ahead, totals$name[1])
  }
  described <- if (length(top) > 1) top[length(top)] else min(2, n)
  rest <- if (described < n) seq(described + 1, n) else integer(0)
  lede_start <- if (n == 1) {
    list(fill(TXT$op_scored_one, score[1]))
  } else if (length(top) > 1) {
    list(fill(TXT$op_scored_tie, score[1]))
  } else {
    list(HTML(sprintf(if (close_call) TXT$op_behind_close else TXT$op_behind, htmltools::htmlEscape(totals$name[2]), gap)))
  }
  rest_text <- if (length(rest) == 1) {
    fill(paste0(" ", TXT$op_trails), totals$name[rest], score[rest])
  } else if (length(rest) >= 2) {
    mids <- rest[-length(rest)]
    last <- rest[length(rest)]
    fill(paste0(" ", TXT$op_follows_while),
         paste(fill(TXT$op_follows, totals$name[mids], score[mids]), collapse = ", "),
         totals$name[last], score[last])
  } else ""
  
  # ---- ranked bars, split into the three groups of criteria ----
  bar_rows <- lapply(seq_len(n), function(i) {
    segs <- lapply(names(OP_CATEGORY_CLASS), function(cat) {
      v <- sum(contrib$weighted_contribution[contrib$policy_id == totals$policy_id[i] & contrib$category == cat])
      if (v > 0) tags$span(class = paste("op-bar-segment", OP_CATEGORY_CLASS[[cat]]), style = sprintf("flex: %.4f", v))
    })
    tags$div(class = "op-bar-row",
             op_rank_badge(totals$rank[i]),
             tags$span(class = "op-bar-name", totals$name[i]),
             tags$div(class = "op-bar-track", `aria-label` = sprintf("%s: %.2f out of 3", totals$name[i], score[i]),
                      tags$div(class = "op-bar-stack", style = sprintf("width: %.4f%%", score[i] / MAX_POSSIBLE * 100), segs)),
             tags$strong(class = "op-bar-score", sprintf("%.2f", score[i])))
  })
  
  # ---- strongest / weakest criteria per policy ----
  signal_rows <- lapply(seq_len(n), function(i) {
    seg <- contrib[contrib$policy_id == totals$policy_id[i], ]
    seg$eff <- effective_score(seg$raw_score, seg$is_reverse)
    strong <- seg[seg$eff >= 2, ]
    strong <- strong[order(-strong$weighted_contribution), ]
    weak <- seg[seg$eff <= 1, ]
    weak <- weak[order(-weak$weight_pct), ]
    two <- function(df) unname(head(OP_SHORT[df$criterion_id], 2))
    tags$div(class = "op-signal-row",
             tags$div(class = "op-policy-cell", op_rank_badge(totals$rank[i]), tags$strong(totals$name[i])),
             tags$div(class = "op-signal-list",
                      tags$span(class = "op-signal-icon op-positive", op_icon("check")),
                      op_list(if (nrow(strong) > 0) two(strong) else TXT$op_nothing_stands_out)),
             tags$div(class = "op-signal-list",
                      tags$span(class = "op-signal-icon op-caution", op_icon("alert")),
                      op_list(if (nrow(weak) > 0) two(weak) else TXT$op_no_weak_spots)))
  })
  
  crit_note <- if (n_criteria == nrow(criteria)) {
    fill(TXT$op_based_all, n_criteria)
  } else {
    fill(TXT$op_based_some, n_criteria, nrow(criteria))
  }
  left_note <- if (length(left_out) > 0) {
    fill(paste0(" ", TXT$left_out_note),
         if (length(left_out) == 1) TXT$left_out_it else TXT$left_out_them, paste(left_out, collapse = ", "))
  } else ""
  today <- sub(" 0", " ", format(Sys.Date(), "%B %d, %Y"))
  
  tags$article(
    class = "onepage op-sheet",
    tags$header(class = "op-header",
                tags$div(class = "op-brand", tags$span(class = "op-brand-mark", op_icon("report")),
                         tags$strong(TXT$app_title)),
                tags$div(class = "op-meta", tags$span(TXT$op_sheet_label), tags$strong(today))),
    tags$section(class = "op-hero",
                 tags$p(class = "op-eyebrow", TXT$at_a_glance),
                 tags$h1(headline),
                 tags$p(class = "op-lede", lede_start, rest_text)),
    tags$section(class = "op-comparison", `aria-label` = TXT$op_compare_title,
                 tags$div(class = "op-section-heading",
                          tags$div(tags$p(class = "op-eyebrow", TXT$op_weighted_results), tags$h2(TXT$op_compare_title)),
                          tags$span(class = "op-maximum", fill(TXT$op_max_score, MAX_POSSIBLE))),
                 tags$div(class = "op-chart", bar_rows,
                          tags$div(class = "op-axis", tags$span("0"), tags$span("1"), tags$span("2"), tags$span("3"))),
                 tags$div(class = "op-legend",
                          lapply(names(OP_CATEGORY_CLASS), function(cat)
                            tags$span(tags$i(class = OP_CATEGORY_CLASS[[cat]]), OP_CATEGORY_LABEL[[cat]])))),
    tags$section(class = "op-signals", `aria-label` = TXT$op_signals_title,
                 tags$div(class = "op-section-heading op-signals-heading",
                          tags$div(tags$p(class = "op-eyebrow", TXT$op_signals_eyebrow), tags$h2(TXT$op_signals_title)),
                          tags$p(TXT$op_signals_sub)),
                 tags$div(class = "op-signal-table",
                          tags$div(class = "op-signal-head", tags$span(TXT$op_col_policy), tags$span(TXT$op_col_strongest), tags$span(TXT$op_col_weakest)),
                          signal_rows)),
    tags$section(class = "op-discussion",
                 tags$div(class = "op-discussion-intro", tags$span(class = "op-discussion-number", "3"),
                          tags$div(tags$p(class = "op-eyebrow", TXT$op_meeting_eyebrow), tags$h2(TXT$op_questions_title))),
                 tags$ol(tags$li(TXT$op_question_1),
                         tags$li(TXT$op_question_2),
                         tags$li(TXT$op_question_3))),
    tags$footer(class = "op-footer",
                tags$p(tags$strong(paste0(TXT$op_calc_title, " ")), crit_note,
                       paste0(" ", TXT$op_calc_text),
                       left_note),
                tags$span(TXT$op_footer_tag))
  )
}

# The Ranking page has two buttons: the full report and the one-page summary.
results_buttons <- function() {
  div(class = "print-actions no-print",
      tags$button(type = "button", class = "btn btn-outline-secondary btn-sm print-btn",
                  onclick = "DSTPrint.open('#print-source-results', false)",
                  bs_icon("printer"), TXT$btn_preview_print),
      tags$button(type = "button", class = "btn btn-outline-secondary btn-sm print-btn",
                  onclick = "DSTPrint.open('#print-source-onepage', false)",
                  bs_icon("file-earmark-text"), TXT$btn_one_page))
}

# ============================================================================
#  SECTION 5 · SCORING-PAGE CARDS  [S5]
#  One card per criterion with a dropdown per policy. Look: www/scoring.css.
# ============================================================================

# ---- Scoring page: three-group tabs with dropdowns ------------------------------
# The criteria are shown one group at a time (tabs across the top: Data and evidence,
# Logistical/process, Expected policy support). Each criterion is a card with one
# dropdown per policy. The dropdowns keep the same input ids as before
# (s_<policy>_<criterion>), so the ranking, the progress wheel and the "scores
# missing" check all work unchanged.

# vals: character vector named by policy id; each is "" (not rated) or "0".."3".
sg_select_card <- function(cid, pols, vals, weight, accent) {
  cname <- criteria$name[criteria$id == cid]
  cells <- lapply(pols, function(pid) {
    input_id <- paste0("s_", pid, "_", cid)
    div(class = paste("sg-select-cell", if (identical(vals[[pid]], "")) "sg-blank"),
        div(class = "sg-select-label", policies$name[policies$id == pid]),
        selectizeInput(input_id, NULL, choices = SCORE_GRID_CHOICES, selected = vals[[pid]], width = "100%",
                       # Render the open menu on <body> so the panel's edges can't clip it.
                       options = list(dropdownParent = "body")))
  })
  div(class = "sg-card", style = sprintf("border-left-color:%s;", accent),
      div(class = "sg-card-info",
          div(class = "sg-card-title", div(h3(cname), if (cid %in% names(TXT$reverse_hints)) p(class = "sg-reverse-hint", TXT$reverse_hints[[cid]])), span(class = "sg-weight", fill(TXT$card_weight_badge, weight)))),
      div(class = "sg-selects", cells))
}

# ============================================================================
#  SECTION 6 · GLOSSARY AND WEIGHT HELPERS  [S6]
#  The glossary entries themselves are in content.R.
# ============================================================================

# ---- Jargon glossary -------------------------------------------------
# Wraps the first occurrence of a known acronym in a block of text with a
# dotted-underline <abbr>, so hovering (or tapping, on touch devices that
# support it) shows a plain-language definition right where the term first
# appears, instead of sending someone to go look it up.

glossify <- function(text) {
  parts <- list(text)
  for (term in names(GLOSSARY)) {
    new_parts <- list()
    done <- FALSE
    for (p in parts) {
      if (!done && is.character(p) && grepl(term, p, fixed = TRUE)) {
        m <- regexpr(term, p, fixed = TRUE)
        idx <- m[1]; len <- attr(m, "match.length")
        before <- substr(p, 1, idx - 1)
        after  <- substr(p, idx + len, nchar(p))
        if (before != "") new_parts[[length(new_parts) + 1]] <- before
        new_parts[[length(new_parts) + 1]] <- tags$abbr(class = "glossary-term", title = GLOSSARY[[term]], term)
        if (after != "") new_parts[[length(new_parts) + 1]] <- after
        done <- TRUE
      } else {
        new_parts[[length(new_parts) + 1]] <- p
      }
    }
    parts <- new_parts
  }
  # keep line breaks typed as \n in content.R
  unlist(lapply(parts, function(p) if (is.character(p)) text_lines(p) else list(p)), recursive = FALSE)
}

# Small helper: a colored dot matching a criterion's legend/chart color, used
# next to its name on the Weights and Scoring pages so the color mapping is
# learned before the person ever reaches the results page.
crit_dot <- function(cid) {
  span(class = "legend-dot", style = sprintf("background:%s;", crit_colors[[cid]]))
}

compute_initial_weights <- function(included_ids) {
  base <- setNames(criteria$default_weight, criteria$id)
  included_base_sum <- sum(base[included_ids])
  excluded_sum <- 100 - included_base_sum
  n <- length(included_ids)
  add <- if (n > 0) excluded_sum / n else 0
  raw <- base[included_ids] + add
  rounded <- round(raw)
  diff <- 100 - sum(rounded)
  if (diff != 0 && n > 0) {
    max_id <- names(raw)[which.max(raw)]
    rounded[max_id] <- rounded[max_id] + diff
  }
  rounded
}

# spread_weights(): take the weights the person has typed (base, one per id in
# ids) and spread whatever is missing from (or over) 100 evenly across them.
# Used when the set of selected criteria changes after weights were already
# set, so customised weights are kept but still add up to 100.
spread_weights <- function(base, ids) {
  n <- length(ids)
  # (pmax keeps the names of its FIRST argument, so the weights go first -- otherwise
  # the result loses its criterion names and the Weights page fails to find its values.)
  raw <- pmax(base + (100 - sum(base)) / n, 0)
  rounded <- round(raw)
  names(rounded) <- ids
  diff <- 100 - sum(rounded)
  if (diff != 0 && n > 0) {
    k <- which.max(rounded)
    rounded[k] <- rounded[k] + diff
  }
  rounded
}

# ============================================================================
#  SECTION 7 · READING THE SCORES FILE  [S7]
#  Loads prefilled ratings from scores_data1.xlsx / scores_data.xlsx.
# ============================================================================

## ---- Backend scores file -------------------------------------------------
## Instead of a visible upload control, the app looks for a fixed .xlsx file
## sitting next to app.R and loads it automatically on startup. To update the
## scores, replace/edit this file on the server and restart the app (or just
## refresh the session if it's re-read per session, see below) -- end users
## never see a file picker.
# Which scores file to load. scores_data1* (the prepopulated testing copy)
# wins over scores_data* when both exist; delete/move the "1" file for real
# users and the app falls back to scores_data.xlsx automatically.
# Matching is forgiving: case-insensitive, and tolerates names like
# "scores_data1.xlsx.xlsx" (a Mac/Windows hidden-extension accident).
# Excel's temporary lock files ("~$...") are ignored. The folder checked is
# the app's own folder when known, otherwise the working directory.
pick_scores_file <- function() {
  dirs <- unique(c(shiny::getShinyOption("appDir"), getwd()))
  dirs <- dirs[!is.null(dirs) & !is.na(dirs) & dir.exists(dirs)]
  for (d in dirs) {
    all_files <- list.files(d, pattern = "\\.xlsx", ignore.case = TRUE)
    all_files <- all_files[!startsWith(all_files, "~$")]
    test_file <- all_files[grepl("^scores_data1", all_files, ignore.case = TRUE)]
    base_file <- all_files[grepl("^scores_data(?!1)", all_files, ignore.case = TRUE, perl = TRUE)]
    if (length(test_file) > 0) return(file.path(d, test_file[1]))
    if (length(base_file) > 0) return(file.path(d, base_file[1]))
  }
  file.path(getwd(), "scores_data.xlsx")  # nothing found; read_scores_file() reports it
}

parse_score_val <- function(raw_s) {
  if (length(raw_s) == 0 || is.na(raw_s)) return(NA_character_)
  if (is.numeric(raw_s)) {
    if (!is.na(raw_s) && round(raw_s) %in% 0:3) return(as.character(round(raw_s)))
    return(NA_character_)
  }
  txt <- tolower(trimws(as.character(raw_s)))
  if (txt == "") return(NA_character_)
  num <- suppressWarnings(as.numeric(txt))
  if (!is.na(num) && num == round(num) && round(num) %in% 0:3) return(as.character(round(num)))
  nm_idx <- match(txt, tolower(names(score_choices)))
  if (!is.na(nm_idx)) return(unname(score_choices[nm_idx]))
  if (txt %in% score_choices) return(txt)
  NA_character_
}

## Lowercases and strips punctuation/extra spaces so "The public's support..."
## matches whether the apostrophe is straight, curly, or missing.
norm_txt <- function(x) {
  x <- tolower(trimws(as.character(x)))
  trimws(gsub("[^[:alnum:]]+", " ", x))
}

## Reads a scores workbook from disk and returns a nested list
## matched[[criterion_id]][[policy_id]] -> "0".."3", plus bookkeeping info.
## Accepts EITHER layout:
##   (A) one row per policy, one column per criterion, or
##   (B) one row per criterion, one column per policy.
## Headers/names are matched forgivingly (case, punctuation, and partial
## names like "Flavor" for "Flavor ban" are tolerated).
## Returns list(error = "...") if the file is missing or can't be parsed --
## callers treat that as "no prefilled scores" and leave the cells blank.
read_scores_file <- function(path) {
  if (!file.exists(path)) {
    return(list(error = sprintf("No scores file found at '%s'.", path)))
  }
  tryCatch({
    df <- as.data.frame(readxl::read_excel(path, col_types = "text"),
                        stringsAsFactors = FALSE, check.names = FALSE)
    if (nrow(df) == 0 || ncol(df) < 2) stop("The file needs at least one data row and two columns.")
    headers <- names(df)
    
    pol_key <- norm_txt(policies$name)
    pol_id_key <- norm_txt(policies$id)
    match_policy <- function(x) {
      k <- norm_txt(x)
      if (is.na(k) || k == "") return(NA_character_)
      i <- match(k, pol_key)
      if (is.na(i)) i <- match(k, pol_id_key)
      if (is.na(i)) {
        hit <- which(startsWith(pol_key, k) | startsWith(k, pol_key))
        if (length(hit) == 1) i <- hit
      }
      if (is.na(i)) NA_character_ else policies$id[i]
    }
    
    crit_key <- norm_txt(criteria$name)
    crit_id_key <- norm_txt(criteria$id)
    match_crit <- function(x) {
      k <- norm_txt(x)
      if (is.na(k) || k == "") return(NA_character_)
      i <- match(k, crit_key)
      if (is.na(i)) i <- match(k, crit_id_key)
      # Legacy header: the budget column used to be called "Projected
      # budgetary impact"; still accept it so older scores files load.
      if (is.na(i) && k == "projected budgetary impact") i <- match("budget", criteria$id)
      if (is.na(i) && nchar(k) >= 4) {
        hit <- which(grepl(k, crit_key, fixed = TRUE) |
                       vapply(crit_key, function(ck) grepl(ck, k, fixed = TRUE), logical(1)))
        if (length(hit) == 1) i <- hit
      }
      if (is.na(i)) NA_character_ else criteria$id[i]
    }
    
    count_hits <- function(vals, f) sum(!is.na(vapply(vals, f, character(1), USE.NAMES = FALSE)))
    
    hdr_pol <- vapply(headers, match_policy, character(1), USE.NAMES = FALSE)
    pol_in_col <- vapply(df, count_hits, numeric(1), f = match_policy)
    
    matched <- list()
    unmatched_rows <- c()
    unmatched_cols <- c()
    
    if (max(pol_in_col) > 0 && max(pol_in_col) >= sum(!is.na(hdr_pol))) {
      # Layout A: policies down the rows
      pc <- which.max(pol_in_col)
      col_cid <- vapply(headers, match_crit, character(1), USE.NAMES = FALSE)
      col_cid[pc] <- NA_character_
      unmatched_cols <- headers[is.na(col_cid) & seq_along(headers) != pc]
      for (i in seq_len(nrow(df))) {
        pid <- match_policy(df[[pc]][i])
        if (is.na(pid)) {
          if (!is.na(df[[pc]][i]) && trimws(df[[pc]][i]) != "") unmatched_rows <- c(unmatched_rows, df[[pc]][i])
          next
        }
        for (j in which(!is.na(col_cid))) {
          sval <- parse_score_val(df[[j]][i])
          if (is.na(sval)) next
          cid <- col_cid[j]
          if (is.null(matched[[cid]])) matched[[cid]] <- list()
          matched[[cid]][[pid]] <- sval
        }
      }
    } else if (sum(!is.na(hdr_pol)) > 0) {
      # Layout B: policies across the columns
      crit_in_col <- vapply(df, count_hits, numeric(1), f = match_crit)
      if (max(crit_in_col) == 0) stop("Found policy names in the headers but no recognizable criterion names in any column.")
      cc <- which.max(crit_in_col)
      unmatched_cols <- headers[is.na(hdr_pol) & seq_along(headers) != cc]
      for (i in seq_len(nrow(df))) {
        cid <- match_crit(df[[cc]][i])
        if (is.na(cid)) {
          if (!is.na(df[[cc]][i]) && trimws(df[[cc]][i]) != "") unmatched_rows <- c(unmatched_rows, df[[cc]][i])
          next
        }
        for (j in which(!is.na(hdr_pol))) {
          sval <- parse_score_val(df[[j]][i])
          if (is.na(sval)) next
          pid <- hdr_pol[j]
          if (is.null(matched[[cid]])) matched[[cid]] <- list()
          matched[[cid]][[pid]] <- sval
        }
      }
    } else {
      stop("Couldn't find any policy names (Flavor ban, ENDS tax, ENDS registry, T21 enforcement) in the rows or column headers.")
    }
    
    list(matched = matched, unmatched_rows = unique(unmatched_rows),
         unmatched_cols = unmatched_cols, n = nrow(df))
  }, error = function(e) list(error = conditionMessage(e)))
}

# ============================================================================
#  SECTION 8 · THE STEPS  [S8]
#  step_ids are internal names (do not translate). The visible step names
#  (step_labels), the timeline and the pop-up messages are in content.R.
# ============================================================================

step_ids    <- c("intro", "example", "policy_desc", "criteria", "weights", "scoring", "results", "next_steps", "references")



# ============================================================================
#  SECTION 9 · BROWSER SCRIPTS  [S9]
#  JavaScript for the print window, pop-ups, tabs and dropdown highlighting.
#  Styles for them: www/components.css and www/scoring.css.
# ============================================================================

# Wording that the browser-side scripts need (print window buttons, pop-up messages).
# The text itself is in content.R; this just hands it to the page as window.DST_TEXT.
DST_TEXT_JS <- paste0("window.DST_TEXT = ", jsonlite::toJSON(list(
  printPreview    = TXT$print_preview_title,
  printButton     = TXT$print_button,
  close           = TXT$print_close,
  allGroupsDone   = TXT$cheer_all_groups_done,
  groupDone       = TXT$cheer_group_done,
  groupsLeftOne   = TXT$cheer_groups_left_one,
  groupsLeftMany  = TXT$cheer_groups_left_many
), auto_unbox = TRUE), ";")

# ---- Print preview: client-side script + styles ---------------------------
# DSTPrint.open(selector, autoPrint) copies the chosen section into a
# full-screen preview "sheet" (stripping ids, click handlers, and anything
# marked .no-print, and expanding collapsed breakdowns). While the preview is
# open, the print stylesheet hides the rest of the app so only the sheet
# prints. autoPrint = TRUE also starts the browser print dialog right away.
DST_PRINT_JS <- "
window.DSTPrint = (function() {
  var overlay = null;
  // Wording comes from content.R (window.DST_TEXT); the second argument is a fallback.
  function T(k, d) { return (window.DST_TEXT && window.DST_TEXT[k]) || d; }
  function mk(tag, cls, text) {
    var n = document.createElement(tag);
    if (cls) n.className = cls;
    if (text) n.textContent = text;
    return n;
  }
  function onKey(e) { if (e.key === 'Escape') close(); }
  function close() {
    if (overlay) { overlay.remove(); overlay = null; }
    document.body.classList.remove('print-preview-open');
    document.removeEventListener('keydown', onKey);
  }
  function buildClone(sel) {
    var src = document.querySelector(sel);
    if (!src) return null;
    var c = src.cloneNode(true);
    c.classList.remove('print-source-hidden');
    c.removeAttribute('id');
    c.querySelectorAll('[id]').forEach(function(n) { n.removeAttribute('id'); });
    c.querySelectorAll('[onclick]').forEach(function(n) { n.removeAttribute('onclick'); });
    c.querySelectorAll('.no-print').forEach(function(n) { n.remove(); });
    c.querySelectorAll('details').forEach(function(d) { d.setAttribute('open', ''); });
    return c;
  }
  function open(sel, autoPrint) {
    close();
    var clone = buildClone(sel);
    if (!clone) return;
    overlay = mk('div');
    overlay.id = 'print-preview';
    var bar = mk('div', 'pp-toolbar no-print');
    bar.appendChild(mk('span', 'pp-title', T('printPreview', 'Print preview')));
    var pbtn = mk('button', 'btn btn-light btn-sm', T('printButton', 'Print / save as PDF'));
    pbtn.type = 'button';
    pbtn.onclick = function() { window.print(); };
    var cbtn = mk('button', 'btn btn-outline-light btn-sm', T('close', 'Close'));
    cbtn.type = 'button';
    cbtn.onclick = close;
    bar.appendChild(pbtn);
    bar.appendChild(cbtn);
    var scroll = mk('div', 'pp-scroll');
    var sheet = mk('div', 'pp-sheet');
    if (clone.querySelector && clone.querySelector('.onepage')) sheet.classList.add('pp-flat');
    var card = mk('div', 'dst-card pp-card');
    card.appendChild(clone);
    sheet.appendChild(card);
    scroll.appendChild(sheet);
    overlay.appendChild(bar);
    overlay.appendChild(scroll);
    document.body.appendChild(overlay);
    document.body.classList.add('print-preview-open');
    document.addEventListener('keydown', onKey);
    if (autoPrint) {
      window.addEventListener('afterprint', function done() {
        window.removeEventListener('afterprint', done);
        close();
      });
      setTimeout(function() { window.print(); }, 200);
    }
  }
  // Normal browser printing (Cmd/Ctrl+P): collapsed breakdowns would print empty,
  // so open them just for the print job and put them back afterwards.
  window.addEventListener('beforeprint', function() {
    document.querySelectorAll('details.policy-report-details').forEach(function(d) {
      d.setAttribute('data-was-open', d.open ? '1' : '0');
      d.open = true;
    });
  });
  window.addEventListener('afterprint', function() {
    document.querySelectorAll('details.policy-report-details').forEach(function(d) {
      d.open = d.getAttribute('data-was-open') === '1';
      d.removeAttribute('data-was-open');
    });
  });
  return { open: open, close: close };
})();
"

# css_link(): links a style sheet from www/ and adds ?v=<last-edited time> to the address,
# so browsers always load the newest copy after you edit or republish (otherwise a browser
# can keep showing an old cached version of the CSS).
css_link <- function(file) {
  tags$link(rel = "stylesheet", type = "text/css",
            href = paste0("www/", file, "?v=", as.integer(file.mtime(file.path("www", file)))))
}

# ============================================================================
#  SECTION 10 · THE PAGE FRAME (UI)  [S10]
#  Loads the style sheets from www/, the scripts, and the sidebar.
# ============================================================================

ui <- page_fillable(
  theme = bs_theme(version = 5, primary = "#003594", base_font = font_google("Inter")),
  tags$head(
    css_link("styles.css"),
    tags$script(HTML(DST_TEXT_JS)),
    tags$script(HTML(DST_PRINT_JS)),
    tags$script(HTML("
      // Policy page: grey out a policy and show its note as soon as 'Yes' is picked.
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name && e.name.indexOf('has_') === 0) {
          var card = document.getElementById('policy_card_' + e.name.substring(4));
          if (card) {
            var yes = (e.value === 'Yes');
            card.classList.toggle('policy-removed', yes);
            var note = card.querySelector('.policy-removed-note');
            if (note) note.style.display = yes ? '' : 'none';
          }
        }
      });
    ")),
    tags$link(rel = "stylesheet",
              href = paste0("https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;600;700&",
                            "family=Newsreader:opsz,wght@6..72,600&display=swap")),
    css_link("components.css"),
    css_link("one-page-summary.css"),
    css_link("scoring.css"),
    tags$script(HTML("
      // Scoring page: show the criteria one group at a time (Data and evidence,
      // Logistical/process, ...). A group appears once every row in the groups above
      // it has a rating for every policy; groups already shown stay shown.
      // A small pop-up message at the bottom of the screen.
      window.dstCheer = function(msg) {
        var el = document.getElementById('dst-cheer');
        if (!el) {
          el = document.createElement('div');
          el.id = 'dst-cheer';
          el.setAttribute('role', 'status');
          var icon = document.createElement('div');
          icon.className = 'cheer-icon';
          icon.textContent = '\u2713';
          var txt = document.createElement('div');
          txt.className = 'cheer-text';
          var bar = document.createElement('div');
          bar.className = 'cheer-timer';
          var close = document.createElement('div');
          close.className = 'cheer-close';
          close.setAttribute('aria-hidden', 'true');
          close.textContent = '\u00d7';
          el.appendChild(close);
          el.appendChild(icon);
          el.appendChild(txt);
          el.appendChild(bar);
          document.body.appendChild(el);
        }
        el.querySelector('.cheer-text').textContent = msg;
        el.classList.remove('show');
        void el.offsetWidth;   // restart the animations each time
        el.classList.add('show');
        window.DSTCheerShownAt = Date.now();
        clearTimeout(window.DSTCheerTimer);
        window.DSTCheerTimer = setTimeout(function() { el.classList.remove('show'); }, 2800);
      };
      // The message goes away on its own after a few seconds, or as soon as you click
      // anywhere (or press Escape).
      window.dstCheerHide = function() {
        var el = document.getElementById('dst-cheer');
        if (el) el.classList.remove('show');
        clearTimeout(window.DSTCheerTimer);
      };
      document.addEventListener('click', function() {
        var el = document.getElementById('dst-cheer');
        // Ignore the click that was already in progress when the message appeared.
        if (el && el.classList.contains('show') && Date.now() - (window.DSTCheerShownAt || 0) > 400) window.dstCheerHide();
      }, true);
      document.addEventListener('keydown', function(e) { if (e.key === 'Escape') window.dstCheerHide(); });
      window.DSTReveal = function() {
        var panels = document.querySelectorAll('.sg-panel');
        var tabs = document.querySelectorAll('.sg-tab');
        if (!panels.length) return;
        var prevDone = true, counting = true, doneCount = 0;
        panels.forEach(function(panel, k) {
          var done = true;
          panel.querySelectorAll('.sg-select-cell').forEach(function(cell) {
            var sel = cell.querySelector('select');
            var blank = !sel || sel.value === '';
            cell.classList.toggle('sg-blank', blank);
            if (blank) done = false;
          });
          var unlocked = prevDone;
          tabs[k].classList.toggle('done', done);
          tabs[k].classList.toggle('locked', !unlocked);
          tabs[k].setAttribute('aria-disabled', unlocked ? 'false' : 'true');
          var next = panel.querySelector('.sg-next');
          if (next) { next.disabled = !done; next.classList.toggle('ready', done); }
          if (!done) prevDone = false;
          if (done && counting) doneCount++; else counting = false;
        });
        // Cheer when another group has just been finished (not on the first draw).
        if (window.DSTDoneCount !== undefined && doneCount > window.DSTDoneCount && doneCount > 0) {
          var name = tabs[doneCount - 1].querySelector('strong').textContent;
          var left = panels.length - doneCount;
          var T = window.DST_TEXT || {};
          window.dstCheer(left === 0
            ? T.allGroupsDone
            : T.groupDone.replace('{group}', name).replace('{left}',
                left === 1 ? T.groupsLeftOne : T.groupsLeftMany.replace('{n}', left)));
          // Then move on to the next group, if the person is still looking at the one they just finished.
          if (left > 0 && window.DSTActive === doneCount - 1) {
            var target = doneCount;
            setTimeout(function() { if (window.DSTActive === target - 1) window.DSTShowGroup(target); }, 1600);
          }
        }
        window.DSTDoneCount = doneCount;
      };
      
      // Pop-up messages sent from the server (when moving on between pages).
      (function registerCheer() {
        if (window.Shiny && Shiny.addCustomMessageHandler) {
          Shiny.addCustomMessageHandler('dst_cheer', function(m) { window.dstCheer(m); });
        } else {
          setTimeout(registerCheer, 50);
        }
      })();
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name && e.name.indexOf('s_') === 0) setTimeout(window.DSTReveal, 0);
      });
    ")),
    tags$script(HTML("
      // Scoring page group tabs: show one group at a time; tabs and the Previous / Next
      // group buttons switch between them.
      (function() {
        window.DSTShowGroup = function(i) {
          var panels = document.querySelectorAll('.sg-panel');
          var tabs = document.querySelectorAll('.sg-tab');
          if (!panels.length) return;
          i = Math.max(0, Math.min(panels.length - 1, i));
          panels.forEach(function(p, k) { p.hidden = (k !== i); });
          tabs.forEach(function(t, k) { t.classList.toggle('active', k === i); });
          window.DSTActive = i;
        };
        document.addEventListener('click', function(e) {
          var t = e.target.closest ? e.target : null;
          if (!t) return;
          var tab = t.closest('.sg-tab');
          if (tab) {
            if (!tab.classList.contains('locked')) window.DSTShowGroup(parseInt(tab.getAttribute('data-group'), 10) - 1);
            return;
          }
          var nx = t.closest('.sg-next');
          if (nx && !nx.disabled) { window.DSTShowGroup((window.DSTActive || 0) + 1); return; }
          var pv = t.closest('.sg-prev');
          if (pv) { window.DSTShowGroup((window.DSTActive || 0) - 1); }
        });
      })();
    ")),
    tags$script(HTML("
      // Hide a cell's 'unscored' dot as soon as its dropdown gets a value,
      // and bring it back if the person sets it back to blank.
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name && e.name.indexOf('s_') === 0) {
          var flag = document.getElementById('flag_' + e.name);
          if (flag) {
            flag.style.display = (e.value === '' || e.value === null) ? '' : 'none';
          }
        }
      });
    "))
  ),
  layout_sidebar(
    sidebar = sidebar(
      title = div(class = "sidebar-brand",
                  div(class = "sidebar-logo-wrap",
                      tags$img(src = "www/pitt_logo.png", class = "sidebar-logo",
                               alt = TXT$logo_alt,
                               onerror = "this.parentElement.style.display='none'")),
                  div(class = "sidebar-title-text", TXT$app_title)
      ),
      width = 250,
      bg = "#00205B",
      fg = "#DCE6F5",
      uiOutput("toc"),
      div(class = "sidebar-reset-wrap",
          actionButton("save_progress", tagList(bs_icon("bookmark"), TXT$save_button),
                       class = "btn-reset-sidebar"),
          actionButton("reset_app", tagList(bs_icon("arrow-counterclockwise"), TXT$sidebar_reset),
                       class = "btn-reset-sidebar"))
    ),
    uiOutput("progress_ring"),
    uiOutput("main_content")
  )
)

# ============================================================================
#  SECTION 11 · THE SERVER  [S11]
#  What happens when people click. In order: reset buttons, progress wheel, sidebar,
#  remembered answers, navigation rules, scoring math, then each page.
# ============================================================================

server <- function(input, output, session) {
  
  current_step <- reactiveVal("intro")
  
  # How far into the tool this person has got (position in step_ids). Pages are
  # worked through in order: Next moves forward one page at a time, and you can
  # go back to -- or forward again to -- any page you have already reached, but
  # you can never skip ahead past it.
  furthest <- reactiveVal(1L)
  
  # Tracks which criterion IDs already have a slider<->number sync observer
  # registered, so re-rendering the Weights page doesn't stack up duplicate
  # observers every time the criteria selection or weights change.
  weight_sync_registered <- new.env()
  
  # (Navigation observers live below, after included_criteria and
  # missing_scores are defined, because go_to() depends on them.)
  
  # ---------------------------------------------------------------
  #  [S11] RESET BUTTONS
  # ---------------------------------------------------------------
  # Reset to defaults: confirm first, since this clears any criteria
  # selections, weights, and scores the person has changed, then reload
  # the whole session so every input goes back to its starting state.
  observeEvent(input$reset_app, {
    showModal(modalDialog(
      title = TXT$modal_reset_title,
      TXT$modal_reset_body,
      footer = tagList(
        modalButton(TXT$btn_cancel),
        actionButton("reset_confirm", TXT$btn_reset, class = "btn-primary")
      )
    ))
  })
  
  observeEvent(input$reset_confirm, {
    removeModal()
    session$reload()
  })
  
  # Weights page only: put the weights back to their starting values. Your
  # criteria choices and scores are not touched.
  observeEvent(input$reset_weights, {
    showModal(modalDialog(
      title = TXT$modal_reset_weights_title,
      TXT$modal_reset_weights_body,
      footer = tagList(
        modalButton(TXT$btn_cancel),
        actionButton("reset_weights_confirm", TXT$btn_reset_weights, class = "btn-primary")
      )
    ))
  })
  
  observeEvent(input$reset_weights_confirm, {
    removeModal()
    ids <- included_criteria()
    defaults <- compute_initial_weights(ids)
    for (id in ids) {
      updateSliderInput(session, paste0("w_slider_", id), value = defaults[[id]])
      updateNumericInput(session, paste0("w_", id), value = defaults[[id]])
    }
    weights_ids(ids)
  })
  
  # ---------------------------------------------------------------
  #  [S11] PROGRESS WHEEL AND SIDEBAR
  # ---------------------------------------------------------------
  # Progress wheel in the top-right corner: how far through the tool this person has
  # got. The early pages count once you've moved past them (so going back doesn't
  # lower it), and each finished Scoring row adds to it.
  output$progress_ring <- renderUI({
    n <- length(step_ids)
    # Progress counts finished pages up to Scoring, then one unit per finished
    # Scoring row (a criterion rated for every policy). 100% = the scoring sheet is
    # completely filled in.
    n_pre <- match("scoring", step_ids) - 1L          # pages before Scoring
    ids <- included_criteria()
    rows_done <- 0L
    if (furthest() > n_pre && length(included_policies()) > 0) {
      rows_done <- sum(!(ids %in% missing_scores()$criterion_id))
    }
    pct <- round(100 * (min(furthest() - 1L, n_pre) + rows_done) / (n_pre + length(ids)))
    cur <- match(current_step(), step_ids)
    label <- if (cur == 1) TXT$progress_start else fill(TXT$progress_step, cur - 1, n - 1)
    div(class = "progress-corner",
        title = fill(TXT$progress_tooltip, label, pct),
        div(class = "progress-ring",
            style = sprintf("background: conic-gradient(#FFB81C %d%%, #E5E7EB 0);", pct),
            div(class = "progress-ring-inner",
                if (pct >= 100) bs_icon("check-circle-fill") else sprintf("%d%%", pct))),
        div(class = "progress-caption", label))
  })
  
  output$toc <- renderUI({
    idx_current <- match(current_step(), step_ids)
    reached <- furthest()
    tagList(lapply(seq_along(step_ids), function(i) {
      id <- step_ids[i]
      cls <- if (id == current_step()) "toc-step active"
      else if (i < idx_current) "toc-step done"
      else "toc-step"
      if (i > reached) cls <- paste(cls, "locked")
      # The Introduction isn't numbered; numbering starts at "Example use case" so the
      # sidebar matches the numbered "What you'll do next" list on the Introduction page.
      marker <- if (i < idx_current) "\u2713" else if (i == 1) tagList(bs_icon("compass")) else as.character(i - 1)
      div(class = cls,
          onclick = sprintf("Shiny.setInputValue('goto_step', '%s', {priority: 'event'})", id),
          span(class = "num", marker),
          step_labels[i])
    }))
  })
  
  # ---------------------------------------------------------------
  #  [S11] ANSWERS TO "DOES YOUR STATE ALREADY HAVE THIS POLICY?"
  # ---------------------------------------------------------------
  # "Does your state already have this policy?" answers (Yes/No per policy).
  # Kept here (not just in the radio buttons) so the answers survive moving
  # between pages. Policies answered "Yes" are left out of the comparison.
  have_policy <- reactiveValues()
  for (pid in policies$id) have_policy[[pid]] <- "No"
  lapply(policies$id, function(pid) {
    force(pid)
    observeEvent(input[[paste0("has_", pid)]], {
      have_policy[[pid]] <- input[[paste0("has_", pid)]]
    }, ignoreInit = TRUE)
  })
  
  included_policies <- reactive({
    policies$id[vapply(policies$id, function(pid) !identical(have_policy[[pid]], "Yes"), logical(1))]
  })
  
  # ---------------------------------------------------------------
  #  [S11] REMEMBERED ANSWERS (criteria, weights, ratings)
  # ---------------------------------------------------------------
  # ---- Remember what has been filled in --------------------------------
  # Every page that has something to fill in (criteria switches, weights, scoring
  # ratings) is re-drawn from scratch when you move between pages, which would
  # normally put it back to its starting state. So the latest value of each of
  # those inputs is copied into `saved`, and each page draws itself from `saved`
  # first. (The policy Yes/No answers are remembered separately, in have_policy.)
  saved <- reactiveValues()
  observe({
    for (nm in grep("^(switch_|w_|s_)", names(input), value = TRUE)) {
      v <- input[[nm]]
      if (!is.null(v)) saved[[nm]] <- v
    }
  })
  # get_in(): the live value of an input, or the remembered value if that page has not been
  # drawn in this session yet (for example right after someone opens a saved-progress link).
  get_in <- function(nm) {
    v <- input[[nm]]
    if (is.null(v)) v <- saved[[nm]]
    v
  }
  
  # Which criteria the saved weights were last set for. If the selection changes
  # afterwards, the Weights page keeps what was typed and spreads the difference.
  weights_ids <- reactiveVal(NULL)
  
  # The weight for each criterion right now: the live input if it exists, else
  # the saved value, else the starting weight (so results still work if the
  # Weights page was skipped). A cleared box counts as 0.
  weights_now <- function(ids) {
    defaults <- compute_initial_weights(ids)
    vapply(ids, function(id) {
      nm <- paste0("w_", id)
      v <- input[[nm]]
      if (is.null(v)) v <- saved[[nm]]
      if (is.null(v)) return(defaults[[id]])
      if (is.na(v)) 0 else as.numeric(v)
    }, numeric(1))
  }
  
  # What the Weights page should show when it is drawn.
  start_weights <- function(ids) {
    defaults <- compute_initial_weights(ids)
    if (length(ids) == 0) return(defaults)
    sv <- vapply(ids, function(id) {
      v <- isolate(saved[[paste0("w_", id)]])
      if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v)
    }, numeric(1))
    if (all(is.na(sv))) return(defaults)                      # nothing saved yet
    prev <- isolate(weights_ids())
    if (!is.null(prev) && setequal(prev, ids) && !anyNA(sv)) return(sv)   # restore exactly
    base <- sv                                                # selection changed: keep typed values,
    fallback <- setNames(criteria$default_weight, criteria$id)[ids]
    base[is.na(base)] <- fallback[is.na(base)]               # starting weight for any new criterion,
    spread_weights(base, ids)                                # then spread the difference evenly
  }
  
  included_criteria <- reactive({
    # A switch that has never been drawn (Criteria page not visited yet) counts as on.
    on <- vapply(criteria$id, function(cid) {
      v <- get_in(paste0("switch_", cid))
      if (is.null(v)) TRUE else isTRUE(v)
    }, logical(1))
    criteria$id[on]
  })
  
  # Every included policy x criterion cell whose dropdown is blank (or hasn't
  # been rendered yet). This is the single definition of "missing".
  missing_scores <- reactive({
    ids <- included_criteria()
    grid <- expand.grid(policy_id = included_policies(), criterion_id = ids,
                        stringsAsFactors = FALSE)
    if (nrow(grid) == 0) return(grid)
    blank <- mapply(function(pid, cid) {
      v <- get_in(paste0("s_", pid, "_", cid))
      is.null(v) || identical(v, "")
    }, grid$policy_id, grid$criterion_id)
    grid[blank, , drop = FALSE]
  })
  # ---------------------------------------------------------------
  #  [S11] SAVE AND RESUME (the "Save my progress" link)
  # ---------------------------------------------------------------
  # progress_code(): packs everything needed to pick up later into one short piece of text.
  # Parts, joined by "~":  v1 ~ page ~ furthest page ~ policy answers (Y/N) ~ criteria switches (1/0)
  #                        ~ weights ~ ratings.   "x" means "not set yet".
  progress_code <- function() {
    pol <- vapply(policies$id, function(pid) if (identical(have_policy[[pid]], "Yes")) "Y" else "N", character(1))
    sw <- vapply(criteria$id, function(cid) {
      v <- get_in(paste0("switch_", cid))
      if (is.null(v)) "x" else if (isTRUE(v)) "1" else "0"
    }, character(1))
    w <- vapply(criteria$id, function(cid) {
      v <- get_in(paste0("w_", cid))
      if (is.null(v) || is.na(v)) "x" else format(as.numeric(v), trim = TRUE, scientific = FALSE)
    }, character(1))
    sc <- unlist(lapply(policies$id, function(pid) {
      vapply(criteria$id, function(cid) {
        v <- get_in(paste0("s_", pid, "_", cid))
        if (is.null(v) || identical(v, "")) "x" else as.character(v)
      }, character(1))
    }))
    paste(c("v1", match(current_step(), step_ids), furthest(), paste(pol, collapse = ""),
            paste(sw, collapse = ""), paste(w, collapse = "_"), paste(sc, collapse = "")),
          collapse = "~")
  }
  
  # restore_progress(): the reverse. Anything that doesn't fit this version of the tool
  # (for example a link made before the criteria list changed) is ignored with a notice.
  restore_progress <- function(code) {
    ok <- tryCatch({
      f <- strsplit(code, "~", fixed = TRUE)[[1]]
      if (length(f) != 7 || f[1] != "v1") stop("format")
      pol <- strsplit(f[4], "")[[1]]
      sw  <- strsplit(f[5], "")[[1]]
      w   <- strsplit(f[6], "_", fixed = TRUE)[[1]]
      sc  <- strsplit(f[7], "")[[1]]
      if (length(pol) != nrow(policies) || length(sw) != nrow(criteria) ||
          length(w) != nrow(criteria) || length(sc) != nrow(policies) * nrow(criteria)) stop("size")
      step_i <- as.integer(f[2])
      far_i  <- as.integer(f[3])
      if (is.na(step_i) || is.na(far_i)) stop("step")
      for (i in seq_along(policies$id)) {
        have_policy[[policies$id[i]]] <- if (pol[i] == "Y") "Yes" else "No"
      }
      for (i in seq_len(nrow(criteria))) {
        cid <- criteria$id[i]
        if (sw[i] != "x") saved[[paste0("switch_", cid)]] <- (sw[i] == "1")
        if (w[i] != "x") saved[[paste0("w_", cid)]] <- as.numeric(w[i])
      }
      k <- 0L
      for (pid in policies$id) {
        for (cid in criteria$id) {
          k <- k + 1L
          if (sc[k] != "x") saved[[paste0("s_", pid, "_", cid)]] <- sc[k]
        }
      }
      weights_ids(criteria$id[sw != "0"])
      far_i <- max(1L, min(far_i, length(step_ids)))
      furthest(far_i)
      current_step(step_ids[max(1L, min(step_i, far_i))])
      TRUE
    }, error = function(e) FALSE)
    if (ok) {
      showNotification(TXT$restore_notice, type = "message", duration = 6)
    } else {
      showNotification(TXT$restore_failed, type = "warning", duration = 8)
    }
  }
  
  # When the page opens with ?p=... on the end of the address, restore from it once.
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    if (!is.null(q$p) && nzchar(q$p)) {
      restore_progress(q$p)
      updateQueryString("?", mode = "replace")   # so a page refresh doesn't reload the old save
    }
  }, once = TRUE)
  
  # The Save my progress button: show the link in a window with a Copy button.
  observeEvent(input$save_progress, {
    cd <- session$clientData
    base <- paste0(cd$url_protocol, "//", cd$url_hostname,
                   if (isTRUE(nzchar(cd$url_port))) paste0(":", cd$url_port), cd$url_pathname)
    link <- paste0(base, "?p=", progress_code())
    copy_js <- sprintf(
      "var b=document.getElementById('save_link_box'); b.select(); if (navigator.clipboard) { navigator.clipboard.writeText(b.value); } else { document.execCommand('copy'); } this.textContent='%s';",
      gsub("'", "\\\\'", TXT$save_copied))
    showModal(modalDialog(
      title = TXT$save_modal_title,
      p(TXT$save_modal_intro),
      tags$input(id = "save_link_box", type = "text", class = "form-control save-link-box",
                 value = link, readonly = "readonly", onclick = "this.select()"),
      tags$button(type = "button", class = "btn btn-primary btn-sm save-copy-btn",
                  onclick = copy_js, bs_icon("clipboard"), TXT$save_copy),
      p(class = "save-note", TXT$save_modal_note),
      easyClose = TRUE, footer = modalButton(TXT$save_close)
    ))
  })
  # ---------------------------------------------------------------
  #  [S11] NAVIGATION RULES
  # ---------------------------------------------------------------
  # All navigation goes through here. Anything at or past the Ranking step
  # is blocked while scores are missing; the person is sent to Scoring
  # with a message instead.
  go_to <- function(target, via_next = FALSE) {
    target_idx <- match(target, step_ids)
    if (target_idx > furthest() + 1L || (target_idx == furthest() + 1L && !via_next)) {
      showNotification(TXT$skip_notice,
                       type = "message", duration = 4)
      return(invisible(FALSE))
    }
    if (match(target, step_ids) >= match("scoring", step_ids) && length(included_policies()) == 0) {
      current_step("policy_desc")
      showModal(modalDialog(
        title = TXT$no_policies_title,
        TXT$no_policies_body,
        easyClose = TRUE, footer = modalButton(TXT$btn_ok)
      ))
      return(invisible(FALSE))
    }
    if (match(target, step_ids) >= match("results", step_ids)) {
      n_missing <- nrow(missing_scores())
      if (n_missing > 0) {
        current_step("scoring")
        showModal(modalDialog(
          title = TXT$missing_modal_title,
          if (n_missing == 1) TXT$missing_modal_one else fill(TXT$missing_modal_many, n_missing),
          easyClose = TRUE, footer = modalButton(TXT$btn_ok)
        ))
        return(invisible(FALSE))
      }
    }
    current_step(target)
    if (target_idx > furthest()) {
      furthest(target_idx)
      msg <- TRANSITION_MSG[target]
      if (!is.na(msg)) session$sendCustomMessage("dst_cheer", unname(msg))
    }
    invisible(TRUE)
  }
  
  observeEvent(input$goto_step, go_to(input$goto_step))
  observeEvent(input$nav_next, {
    idx <- match(current_step(), step_ids)
    if (idx < length(step_ids)) go_to(step_ids[idx + 1], via_next = TRUE)
  })
  observeEvent(input$nav_back, {
    idx <- match(current_step(), step_ids)
    if (idx > 1) current_step(step_ids[idx - 1])
  })
  
  weight_total <- reactive({
    sum(weights_now(included_criteria()))
  })
  
  # ---------------------------------------------------------------
  #  [S11] SCORING MATH HOOK-UP (results)
  # ---------------------------------------------------------------
  # ---- results(): gathers this session's inputs (which criteria are
  # included, their weights, and every policy's ratings) and hands them to
  # compute_scores() -- the actual scoring math lives there, up in the
  # SCORING FUNCTION block near the top of this file, not here. This
  # reactive's only job is Shiny plumbing: reading input$... values and
  # reshaping the result into one combined data.frame across all policies.
  results <- reactive({
    if (nrow(missing_scores()) > 0) return(NULL)   # missing scores never count as 0
    
    ids <- included_criteria()
    if (length(ids) == 0) return(NULL)
    w_raw <- weights_now(ids)
    
    if (length(included_policies()) == 0) return(NULL)
    
    do.call(rbind, lapply(included_policies(), function(pid) {
      s_num <- sapply(ids, function(cid) as.numeric(get_in(paste0("s_", pid, "_", cid))))
      names(s_num) <- ids
      cbind(policy_id = pid, compute_scores(s_num, w_raw))
    }))
  })
  
  # ---------------------------------------------------------------
  #  [S11] PREFILLED SCORES
  # ---------------------------------------------------------------
  # ---- Backend scores load (no user-facing upload UI) -----------------
  # Reads the scores file (see pick_scores_file) once per session at startup. If the file is
  # missing or fails to parse, uploaded_scores stays empty and every
  # scoring cell just shows blank, ready to be filled in by hand -- nothing
  # is shown to the person using the tool either way.
  
  scores_path <- pick_scores_file()
  message("Working directory: ", getwd())
  message("Loading scores from: ", scores_path)
  startup_result <- read_scores_file(scores_path)
  if (is.null(startup_result$error)) {
    n_cells <- sum(vapply(startup_result$matched, length, integer(1)))
    message("Scores loaded: ", n_cells, " cells filled from ", startup_result$n, " rows.")
    if (length(startup_result$unmatched_cols) > 0)
      message("  Column headers not recognized (ignored): ",
              paste(startup_result$unmatched_cols, collapse = "; "))
    if (length(startup_result$unmatched_rows) > 0)
      message("  Policy names not recognized (ignored): ",
              paste(startup_result$unmatched_rows, collapse = "; "))
  }
  uploaded_scores <- reactiveVal(
    if (is.null(startup_result$error)) startup_result$matched else list()
  )
  if (!is.null(startup_result$error)) {
    message("Backend scores file not loaded: ", startup_result$error)
  }
  
  # ---------------------------------------------------------------------
  
  # ---------------------------------------------------------------
  #  [S11] WEIGHTS PAGE PIECES
  # ---------------------------------------------------------------
  # NOTE: the Weights and Scoring pages are built by plain functions (not separate outputs) and
  # called from main_content below. That way each visit draws them fresh from `saved`, exactly like
  # the Criteria page, instead of Shiny re-showing an old copy that overwrites the saved answers.
  weight_sliders_ui <- function() {
    ids <- included_criteria()
    defaults <- start_weights(ids)   # saved weights if there are any, else the starting weights
    weights_ids(ids)
    
    # Register a one-time two-way sync between each criterion's slider and
    # its exact numeric field (dragging updates the number; typing updates
    # the slider position).
    for (id in ids) {
      if (is.null(weight_sync_registered[[id]])) {
        weight_sync_registered[[id]] <- TRUE
        local({
          cid <- id
          slider_input_id <- paste0("w_slider_", cid)
          number_input_id <- paste0("w_", cid)
          
          observeEvent(input[[slider_input_id]], {
            val <- input[[slider_input_id]]
            if (!is.null(val) && !identical(val, input[[number_input_id]])) {
              updateNumericInput(session, number_input_id, value = val)
            }
          }, ignoreInit = TRUE)
          
          observeEvent(input[[number_input_id]], {
            val <- input[[number_input_id]]
            if (!is.null(val) && !is.na(val) && !identical(val, input[[slider_input_id]])) {
              updateSliderInput(session, slider_input_id, value = val)
            }
          }, ignoreInit = TRUE)
        })
      }
    }
    
    header <- fluidRow(
      column(6, div(class = "cat-label", TXT$weights_col_criterion)),
      column(4, div(class = "cat-label", TXT$weights_col_slider)),
      column(2, div(class = "cat-label", TXT$weights_col_value))
    )
    rows <- list()
    current_cat <- NULL
    for (id in ids) {
      cat_i  <- criteria$category[criteria$id == id]
      accent <- category_colors[[cat_i]]
      if (!identical(cat_i, current_cat)) {
        current_cat <- cat_i
        rows[[length(rows) + 1]] <- div(class = "cat-label weight-cat-label",
                                        style = sprintf("color:%s;", accent), current_cat)
      }
      label <- criteria$name[criteria$id == id]
      rows[[length(rows) + 1]] <- fluidRow(
        class = "weight-row accent-line", style = sprintf("border-left-color:%s;", accent),
        column(6, div(style = "display:flex; align-items:center; gap:8px;", label)),
        column(4, sliderInput(paste0("w_slider_", id), NULL, min = 0, max = 100,
                              value = defaults[[id]], step = 1, ticks = FALSE, width = "100%")),
        column(2, numericInput(paste0("w_", id), NULL, value = defaults[[id]], min = 0, max = 100, step = 1))
      )
    }
    tagList(header, rows)
  }
  
  output$weight_total_box <- renderUI({
    total <- weight_total()
    diff  <- 100 - total
    ok <- isTRUE(diff == 0)
    status <- if (ok) {
      TXT$weights_balanced
    } else if (diff > 0) {
      if (diff == 1) TXT$weights_left_one else fill(TXT$weights_left_many, diff)
    } else {
      if (abs(diff) == 1) TXT$weights_over_one else fill(TXT$weights_over_many, abs(diff))
    }
    div(class = paste("total-box", if (ok) "ok" else "warn", "total-box-sticky"),
        fill(TXT$weights_total_line, total, status))
  })
  
  # ---------------------------------------------------------------
  #  [S11] SCORING PAGE PIECES
  # ---------------------------------------------------------------
  output$scoring_status <- renderUI({
    n <- nrow(missing_scores())
    if (n == 0) {
      div(class = "dst-hint", bs_icon("check-circle-fill"), paste0(" ", TXT$scoring_all_filled))
    } else {
      div(class = "report-summary-note", bs_icon("exclamation-diamond-fill"),
          if (n == 1) TXT$scoring_missing_one else fill(TXT$scoring_missing_many, n))
    }
  })
  
  scoring_grid_ui <- function() {
    ids <- included_criteria()
    if (length(ids) == 0) return(div(class = "dst-hint", TXT$scoring_no_criteria))
    
    weights <- weights_now(ids)
    names(weights) <- ids
    
    # Group the criteria the same way the Criteria and Weights pages do (Data and
    # evidence, Logistical/process, ...), keeping each group's cards in weight order.
    cat_of <- criteria$category[match(ids, criteria$id)]
    groups <- lapply(unique(criteria$category), function(cat) {
      g <- ids[cat_of == cat]
      g[order(-weights[g])]
    })
    names(groups) <- unique(criteria$category)
    groups <- groups[lengths(groups) > 0]
    n_groups <- length(groups)
    
    up_scores <- uploaded_scores()
    pols <- included_policies()
    
    # A cell's starting value: whatever the person already chose, else the
    # scores file, else blank.
    cell_val <- function(cid, pid) {
      cur <- isolate(saved[[paste0("s_", pid, "_", cid)]])
      if (!is.null(cur)) return(cur)
      override <- up_scores[[cid]][[pid]]
      if (!is.null(override)) override else ""
    }
    
    group_done <- vapply(groups, function(g) {
      all(vapply(g, function(cid) all(vapply(pols, function(pid) cell_val(cid, pid) != "", logical(1))), logical(1)))
    }, logical(1))
    first_open <- which(!group_done)[1]
    active_i <- if (is.na(first_open)) 1L else first_open   # the group shown first
    
    tabs <- div(class = "sg-tabs", lapply(seq_len(n_groups), function(gi) {
      cat_name <- names(groups)[gi]
      locked <- gi > 1 && !all(group_done[seq_len(gi - 1)])
      n_crit <- length(groups[[gi]])
      tags$button(type = "button",
                  class = paste("sg-tab", if (gi == active_i) "active", if (group_done[[gi]]) "done", if (locked) "locked"),
                  `data-group` = gi, `aria-disabled` = if (locked) "true" else "false",
                  span(class = "sg-tab-num", gi),
                  span(strong(cat_name), tags$small(if (n_crit == 1) TXT$criteria_count_one else fill(TXT$criteria_count_many, n_crit))),
                  span(class = "sg-tab-check", HTML("&#10003;")))
    }))
    
    panels <- lapply(seq_len(n_groups), function(gi) {
      cat_name <- names(groups)[gi]
      accent <- category_colors[[cat_name]]
      tags$section(
        class = "sg-panel", `data-group` = gi, hidden = if (gi != active_i) NA,
        div(class = "sg-panel-head",
            div(span(class = "sg-kicker", fill(TXT$group_of, gi, n_groups)),
                h2(cat_name), p(SG_GROUP_TEXT[[cat_name]])),
            div(class = "sg-panel-note", TXT$group_note)),
        if (any(groups[[gi]] %in% REVERSE_CODED))
          div(class = "reverse-note", bs_icon("arrow-left-right"),
              div(strong(TXT$reverse_note_title), p(text_lines(TXT$reverse_note_text)))),
        div(class = "sg-card-list", lapply(groups[[gi]], function(cid) {
          vals <- vapply(pols, function(pid) cell_val(cid, pid), character(1))
          sg_select_card(cid, pols, vals, weights[[cid]], accent)
        })),
        div(class = "sg-foot",
            if (gi > 1) tags$button(type = "button", class = "btn btn-link sg-prev", TXT$group_prev) else div(),
            span(fill(TXT$group_of, gi, n_groups)),
            if (gi < n_groups) tags$button(type = "button", class = "btn btn-primary sg-next",
                                           disabled = if (!group_done[[gi]]) NA, TXT$group_next) else div())
      )
    })
    
    div(class = "sg-root", tabs, panels,
        tags$script(HTML(sprintf(
          "window.DSTDoneCount = undefined; setTimeout(function() { if (window.DSTShowGroup) window.DSTShowGroup(%d); if (window.DSTReveal) window.DSTReveal(); }, 60);",
          active_i - 1L))))
  }
  
  # ---------------------------------------------------------------
  #  [S11] ONE-PAGE SUMMARY OUTPUT
  # ---------------------------------------------------------------
  # One-page summary (see op_summary above). It sits in a hidden container on the
  # Ranking page; the "One-page summary" button copies it into the preview window.
  output$onepage_summary <- renderUI({
    contrib <- results()
    if (is.null(contrib)) return(NULL)
    op_summary(contrib,
               n_criteria = length(included_criteria()),
               left_out = policies$name[!(policies$id %in% included_policies())])
  })
  outputOptions(output, "onepage_summary", suspendWhenHidden = FALSE)
  
  # ---------------------------------------------------------------
  #  [S11] RANKING PAGE PIECES (summary box, policy cards, chart)
  # ---------------------------------------------------------------
output$report_summary <- renderUI({
    contrib <- results()
    if (is.null(contrib)) return(NULL)
    
    totals <- aggregate(weighted_contribution ~ policy_id, contrib, sum)
    totals$policy_name <- policies$name[match(totals$policy_id, policies$id)]
    totals <- totals[order(-totals$weighted_contribution), ]
    n_policies <- nrow(totals)
    
    # Policies tie when their scores are equal to two decimals (the same rule the ranking uses).
    shown <- round(totals$weighted_contribution, 2)
    top_rows <- which(shown == max(shown))
    low_rows <- which(shown == min(shown))
    all_tied <- n_policies > 1 && length(top_rows) == n_policies
    
    # Headline: who scored highest and lowest. A single highest or lowest policy also names its
    # biggest drivers; if policies tie, the sentence just says that they tied.
    if (all_tied) {
      headline <- fill(TXT$report_all_tied, op_join(totals$policy_name),
                       totals$weighted_contribution[1], MAX_POSSIBLE)
    } else {
      if (length(top_rows) > 1) {
        headline <- fill(TXT$report_top_tied, op_join(totals$policy_name[top_rows]),
                         totals$weighted_contribution[top_rows[1]], MAX_POSSIBLE)
      } else {
        top_pid  <- totals$policy_id[1]
        top_seg  <- contrib[contrib$policy_id == top_pid, ]
        top_seg  <- top_seg[order(-top_seg$weighted_contribution), ]
        top_seg$cname <- criteria$name[match(top_seg$criterion_id, criteria$id)]
        top_seg$eff_score <- effective_score(top_seg$raw_score, top_seg$is_reverse)
        top_drivers <- head(top_seg$cname[top_seg$eff_score >= 2], 2)
        
        headline <- fill(TXT$report_top,
                         totals$policy_name[1], totals$weighted_contribution[1], MAX_POSSIBLE,
                         if (length(top_drivers) > 0) fill(TXT$report_top_drivers, paste(top_drivers, collapse = TXT$join_and)) else "")
      }
      
      if (n_policies > 1) {
        if (length(low_rows) > 1) {
          headline <- paste0(headline, fill(paste0(" ", TXT$report_low_tied), op_join(totals$policy_name[low_rows]),
                                            totals$weighted_contribution[low_rows[1]], MAX_POSSIBLE))
        } else {
          low_pid <- totals$policy_id[n_policies]
          low_seg <- contrib[contrib$policy_id == low_pid, ]
          low_seg <- low_seg[order(low_seg$weighted_contribution), ]
          low_seg$cname <- criteria$name[match(low_seg$criterion_id, criteria$id)]
          low_seg$eff_score <- effective_score(low_seg$raw_score, low_seg$is_reverse)
          low_drags <- head(low_seg$cname[low_seg$eff_score == 1], 2)
          
          headline <- paste0(headline, fill(paste0(" ", TXT$report_low),
                                            totals$policy_name[n_policies], totals$weighted_contribution[n_policies], MAX_POSSIBLE,
                                            if (length(low_drags) > 0) fill(TXT$report_low_drags, paste(low_drags, collapse = TXT$join_and)) else ""))
        }
      }
    }
    
    # Transparency: say plainly how many of the 11 possible criteria this
    # particular comparison actually used, since a reader with no other
    # context has no way to know the team dropped some.
    ids <- included_criteria()
    excluded_names <- criteria$name[!(criteria$id %in% ids)]
    inclusion_note <- if (length(excluded_names) == 0) {
      fill(TXT$report_used_all, nrow(criteria))
    } else {
      fill(TXT$report_used_some,
           length(ids), nrow(criteria), paste(excluded_names, collapse = ", "),
           if (length(excluded_names) == 1) TXT$was else TXT$were)
    }
    
    # Same idea for policies: say which ones were left out because the state
    # already has them.
    left_out <- policies$name[!(policies$id %in% included_policies())]
    policy_note <- if (length(left_out) > 0) {
      fill(TXT$left_out_note,
           if (length(left_out) == 1) TXT$left_out_it else TXT$left_out_them, paste(left_out, collapse = ", "))
    }
    
    div(class = "report-summary",
        div(class = "report-summary-title", TXT$at_a_glance),
        p(class = "report-summary-headline", headline),
        p(class = "report-summary-meta", inclusion_note),
        if (!is.null(policy_note)) p(class = "report-summary-meta", policy_note)
    )
  })
  
  output$policy_reports <- renderUI({
    contrib <- results()
    if (is.null(contrib)) return(NULL)
    
    totals <- aggregate(weighted_contribution ~ policy_id, contrib, sum)
    totals$policy_name <- policies$name[match(totals$policy_id, policies$id)]
    totals <- totals[order(-totals$weighted_contribution), ]
    n_policies <- nrow(totals)
    
    totals$rank <- rank(-round(totals$weighted_contribution, 2), ties.method = "min")  # ties share a rank (1, 2, 2, 4)
    
    cards <- lapply(seq_len(n_policies), function(i) {
      pid   <- totals$policy_id[i]
      rank  <- totals$rank[i]
      tied  <- sum(totals$rank == rank) > 1
      total <- totals$weighted_contribution[i]
      pname <- totals$policy_name[i]
      pdesc <- policies$description[policies$id == pid]
      
      seg <- contrib[contrib$policy_id == pid, ]
      seg <- seg[order(-seg$weighted_contribution), ]
      seg$cname <- criteria$name[match(seg$criterion_id, criteria$id)]
      seg$label <- names(score_choices)[match(as.character(seg$raw_score), score_choices)]
      # The "effective" rating already has reversal applied (see REVERSE_CODED
      # above), so this split works the same way for every criterion: a
      # Medium/High effective rating is a good sign, a None/Low effective
      # rating is a concern -- regardless of which raw rating was typed in.
      seg$eff_score <- effective_score(seg$raw_score, seg$is_reverse)
      
      describe_item <- function(j) {
        if (seg$is_reverse[j]) {
          fill(TXT$card_item_reverse, seg$cname[j], seg$label[j])
        } else {
          fill(TXT$card_item, seg$cname[j], seg$label[j])
        }
      }
      
      # A rating that contributes exactly zero isn't the same as one actively
      # hurting the score -- it's just not a factor either way. Splitting
      # those out keeps "what pulled it down" honest: only ratings that
      # contribute *something*, just less than a Medium/High would, land there.
      boost_idx   <- which(seg$eff_score >= 2)
      boost_idx   <- boost_idx[order(-seg$weighted_contribution[boost_idx])]
      drag_idx    <- which(seg$eff_score == 1)
      drag_idx    <- drag_idx[order(seg$weighted_contribution[drag_idx])]
      neutral_idx <- which(seg$eff_score == 0)
      neutral_idx <- neutral_idx[order(-seg$weight_pct[neutral_idx])]
      
      boost_items <- if (length(boost_idx) > 0) lapply(boost_idx, function(j) tags$li(describe_item(j))) else
        list(tags$li(class = "driver-empty", TXT$card_nothing_boost))
      drag_items <- if (length(drag_idx) > 0) lapply(drag_idx, function(j) tags$li(describe_item(j))) else
        list(tags$li(class = "driver-empty", TXT$card_nothing_drag))
      neutral_items <- if (length(neutral_idx) > 0) lapply(neutral_idx, function(j) tags$li(describe_item(j))) else NULL
      
      lead <- fill(TXT$card_lead,
                   pname, rank, n_policies, if (tied) paste0(" ", TXT$card_tied) else "")
      
      table_rows <- lapply(seq_len(nrow(seg)), function(j) {
        cid <- seg$criterion_id[j]
        tags$tr(
          tags$td(class = "pr-td-crit", seg$cname[j]),
          tags$td(class = "pr-td-rating", seg$label[j]),
          tags$td(class = "pr-td-weight", fill(TXT$table_pts, seg$weight_pct[j])),
          tags$td(class = "pr-td-contrib", sprintf("%.2f", seg$weighted_contribution[j]))
        )
      })
      
      div(class = "policy-report-card",
          div(class = "policy-report-header",
              div(class = paste("policy-report-badge", if (rank == 1) "top"), rank),
              div(class = "policy-report-heading",
                  div(class = "policy-report-name", glossify(pname))
              )
          ),
          p(class = "policy-report-desc", glossify(pdesc)),
          p(class = "policy-report-lead", lead),
          div(class = "driver-grid",
              div(class = "driver-box boost",
                  div(class = "driver-box-title", bs_icon("arrow-up-circle-fill"), TXT$card_boost_title),
                  tags$ul(class = "driver-list", boost_items)),
              div(class = "driver-box drag",
                  div(class = "driver-box-title", bs_icon("arrow-down-circle-fill"), TXT$card_drag_title),
                  tags$ul(class = "driver-list", drag_items)),
              if (!is.null(neutral_items))
                div(class = "driver-box neutral",
                    div(class = "driver-box-title", bs_icon("dash-circle-fill"), TXT$card_neutral_title),
                    tags$ul(class = "driver-list", neutral_items))
          ),
          tags$details(class = "policy-report-details",
                       tags$summary(TXT$card_breakdown),
                       tags$table(class = "policy-report-table",
                                  tags$thead(tags$tr(
                                    tags$th(TXT$table_col_criterion), tags$th(TXT$table_col_rating), tags$th(TXT$table_col_weight), tags$th(TXT$table_col_contribution)
                                  )),
                                  tags$tbody(table_rows)
                       )
          )
      )
    })
    
    tagList(cards)
  })
  
  output$results_board <- renderUI({
    contrib <- results()
    if (is.null(contrib)) {
      return(div(class = "dst-hint", TXT$results_empty))
    }
    
    totals <- aggregate(weighted_contribution ~ policy_id, contrib, sum)
    totals$policy_name <- policies$name[match(totals$policy_id, policies$id)]
    totals <- totals[order(-totals$weighted_contribution), ]
    
    # MAX_POSSIBLE (= 3, defined in the SCORING FUNCTION block) is the
    # fixed ceiling every policy's score is measured against. Scaling bars
    # against that ceiling -- rather than against whatever the top policy
    # happened to score -- means every bar uses its full, honest share of
    # the width, and the percentage doubles as "how close to a perfect
    # score" at a glance.
    
    totals$rank <- rank(-round(totals$weighted_contribution, 2), ties.method = "min")  # ties share a rank (1, 2, 2, 4)
    
    rows <- lapply(seq_len(nrow(totals)), function(i) {
      pid   <- totals$policy_id[i]
      total <- totals$weighted_contribution[i]
      pct   <- max(0, min(100, 100 * total / MAX_POSSIBLE))
      
      seg <- contrib[contrib$policy_id == pid & contrib$weighted_contribution > 0, ]
      seg <- seg[order(match(seg$criterion_id, criteria$id)), ]
      cap_id <- paste0("cap_", pid)
      
      segs_html <- lapply(seq_len(nrow(seg)), function(j) {
        width_pct <- 100 * seg$weighted_contribution[j] / total
        cname <- criteria$name[criteria$id == seg$criterion_id[j]]
        cname_js <- gsub("'", "\\\\'", cname)
        tags$div(
          style = sprintf("width:%.3f%%; background:%s;", width_pct, crit_colors[[seg$criterion_id[j]]]),
          class = "rank-seg",
          title = sprintf("%s: %.2f", cname, seg$weighted_contribution[j]),
          onclick = sprintf(
            "var c=document.getElementById('%s'); c.textContent='%s: %.2f pts'; c.style.display='block';",
            cap_id, cname_js, seg$weighted_contribution[j]
          )
        )
      })
      
      div(class = "rank-card",
          div(class = paste("rank-badge", if (totals$rank[i] == 1) "top"), totals$rank[i]),
          div(class = "rank-main",
              div(class = "rank-top",
                  span(class = "rank-name", totals$policy_name[i])
              ),
              div(class = "rank-bar-track",
                  div(class = paste("rank-bar-fill", if (pct >= 99.5) "full-width"),
                      style = sprintf("width:%.3f%%;", pct), segs_html)
              ),
              div(class = "rank-sub",
                  fill(TXT$results_bar_sub, total, MAX_POSSIBLE)),
              div(id = cap_id, class = "rank-seg-caption")
          )
      )
    })
    
    axis <- div(class = "rank-axis",
                div(class = "spacer"),
                div(class = "rank-axis-labels",
                    span("0"), span("1"), span("2"), span(TXT$results_axis_max))
    )
    
    legend <- div(class = "rank-legend",
                  lapply(seq_len(nrow(criteria)), function(k) {
                    span(class = "legend-chip",
                         span(class = "legend-dot", style = sprintf("background:%s;", crit_colors[[criteria$id[k]]])),
                         criteria$name[k])
                  })
    )
    
    tagList(axis, div(class = "rank-list", rows), legend)
  })
  
  # ---------------------------------------------------------------
  #  [S11] THE PAGES THEMSELVES (one block per page, in order)
  # ---------------------------------------------------------------
  output$main_content <- renderUI({
    step <- current_step()
    # Policies still being compared (isolated: this only changes on the Policy
    # descriptions page, and the page re-draws whenever you navigate).
    pol_in <- policies[policies$id %in% isolate(included_policies()), , drop = FALSE]
    
    body <- switch(step,
                   # ---------- PAGE 1 · INTRODUCTION  (wording: content.R) ----------
                   intro = tagList(
                     page_heading("compass", TXT$intro_heading),
                     p(class = "dst-hint", text_lines(TXT$intro_subtitle)),
                     div(class = "intro-lead",
                         p(text_lines(TXT$intro_p1)),
                         p(text_lines(TXT$intro_p2)),
                         p(text_lines(TXT$intro_p3)), 
                         p(text_lines(TXT$intro_p4)), 
                         p(text_lines(TXT$intro_p5))
                     ),
                     div(class = "intro-checklist",
                         div(class = "intro-checklist-title", TXT$intro_next_title),
                         div(class = "timeline",
                             lapply(seq_along(intro_timeline), function(i) {
                               item <- intro_timeline[[i]]
                               div(class = "timeline-item",
                                   onclick = sprintf("Shiny.setInputValue('goto_step', '%s', {priority: 'event'})",
                                                     item$step),
                                   span(class = "timeline-num", i),
                                   span(class = "timeline-label", item$label))
                             })
                         )
                     )
                   ),
                   # ---------- PAGE 2 · EXAMPLE USE CASE  (wording: content.R) ----------
                   example = tagList(
                     page_heading("signpost-split", TXT$example_heading),
                     p(class = "dst-hint", text_lines(TXT$example_subtitle)),
                     div(class = "example-step",
                         span(class = "enum", "1"),
                         div(strong(TXT$example_1_title), text_lines(paste0(" ", TXT$example_1_text)))),
                     div(class = "example-step",
                         span(class = "enum", "2"),
                         div(strong(TXT$example_2_title), text_lines(paste0(" ", TXT$example_2_text)))),
                     div(class = "example-step",
                         span(class = "enum", "3"),
                         div(strong(TXT$example_3_title), text_lines(paste0(" ", TXT$example_3_text)))),
                     div(class = "example-step",
                         span(class = "enum", "4"),
                         div(strong(TXT$example_4_title), text_lines(paste0(" ", TXT$example_4_text)))),
                     div(class = "example-step",
                         span(class = "enum", "5"),
                         div(strong(TXT$example_5_title), text_lines(paste0(" ", TXT$example_5_text)))),
                     div(class = "example-step",
                         span(class = "enum", "6"),
                         div(strong(TXT$example_6_title), text_lines(paste0(" ", TXT$example_6_text))))
                   ),
                   # ---------- PAGE 3 · POLICY DESCRIPTIONS  (wording: content.R) ----------
                   policy_desc = tagList(
                     page_heading("clipboard-data", TXT$policy_heading),
                     p(class = "dst-hint", text_lines(TXT$policy_subtitle)),
                     lapply(seq_len(nrow(policies)), function(i) {
                       pid <- policies$id[i]
                       has_it <- identical(isolate(have_policy[[pid]]), "Yes")
                       div(id = paste0("policy_card_", pid),
                           class = paste("policy-card", if (has_it) "policy-removed"),
                           div(class = "pname", glossify(policies$name[i])),
                           div(class = "pdesc", glossify(policies$description[i])),
                           div(class = "policy-have",
                               span(class = "policy-have-q", TXT$policy_have_question),
                               radioButtons(paste0("has_", pid), NULL, choices = c("Yes", "No"),
                                            selected = if (has_it) "Yes" else "No", inline = TRUE)),
                           div(class = "policy-removed-note", style = if (!has_it) "display:none;",
                               TXT$policy_left_out_note))
                     })
                   ),
                   # ---------- PAGE 4 · CRITERIA  (wording: content.R) ----------
                   criteria = tagList(
                     page_heading("check2-square", TXT$criteria_heading),
                     p(class = "dst-hint", text_lines(TXT$criteria_subtitle)),
                     intro_box(TXT$criteria_box_title, TXT$criteria_box_text),
                     lapply(unique(criteria$category), function(cat) {
                       sub <- criteria[criteria$category == cat, ]
                       accent <- category_colors[[cat]]
                       tagList(
                         div(class = "cat-label", style = sprintf("color:%s;", accent), cat),
                         lapply(seq_len(nrow(sub)), function(i) {
                           cid <- sub$id[i]
                           on_now <- isolate(saved[[paste0("switch_", cid)]])   # remembered choice (on by default)
                           div(class = "criterion-toggle", style = sprintf("border-left-color:%s;", accent),
                               div(class = "criterion-toggle-main",
                                   div(class = "criterion-toggle-name", sub$name[i]),
                                   div(class = "criterion-toggle-desc", text_lines(sub$description[i]))),
                               tags$label(class = "switch-wrap",
                                          tags$input(type = "checkbox", id = paste0("switch_", cid),
                                                     checked = if (is.null(on_now) || isTRUE(on_now)) "checked"),
                                          tags$span(class = "switch-slider"))
                           )
                         })
                       )
                     })
                   ),
                   # ---------- PAGE 5 · WEIGHTS  (wording: content.R) ----------
                   weights = tagList(
                     page_heading("sliders", TXT$weights_heading),
                     p(class = "dst-hint", text_lines(TXT$weights_subtitle)),
                     intro_box(TXT$weights_box_title, TXT$weights_box_text),
                     div(class = "weights-actions",
                         actionButton("reset_weights", tagList(bs_icon("arrow-counterclockwise"), TXT$weights_reset_button),
                                      class = "btn-outline-secondary btn-sm")),
                     uiOutput("weight_total_box"),
                     isolate(weight_sliders_ui())
                   ),
                   # ---------- PAGE 6 · SCORING  (wording: content.R) ----------
                   scoring = tagList(
                     page_heading("star-half", TXT$scoring_heading),
                     p(class = "dst-hint", text_lines(TXT$scoring_subtitle)),
                     intro_box(TXT$scoring_box_title, TXT$scoring_box_text),
                     div(class = "evidence-reference",
                         div(class = "evidence-reference-title", TXT$scoring_evidence_title),
                         div(class = "evidence-pill-row",
                             lapply(seq_len(nrow(pol_in)), function(i) {
                               pid <- pol_in$id[i]
                               tags$button(
                                 type = "button",
                                 class = paste("evidence-pill", if (i == 1) "active"),
                                 onclick = sprintf(
                                   "document.querySelectorAll('.evidence-pill').forEach(function(b){b.classList.remove('active');}); this.classList.add('active'); document.querySelectorAll('.evidence-pane').forEach(function(p){p.style.display='none';}); document.getElementById('evidence_pane_%s').style.display='block';",
                                   pid
                                 ),
                                 pol_in$name[i]
                               )
                             })
                         ),
                         lapply(seq_len(nrow(pol_in)), function(i) {
                           pid <- pol_in$id[i]
                           ev_text <- pol_in$evidence[i]
                           is_placeholder <- identical(trimws(ev_text), "[insert evidence here]")
                           ev_paragraphs <- lapply(strsplit(ev_text, "\n+")[[1]], function(para) {
                             if (trimws(para) != "") {
                               tags$p(class = if (is_placeholder) "evidence-empty" else NULL, para)
                             }
                           })
                           div(id = paste0("evidence_pane_", pid), class = "evidence-pane",
                               style = if (i != 1) "display:none;", ev_paragraphs)
                         })
                     ),
                     uiOutput("scoring_status"),
                     isolate(scoring_grid_ui())
                   ),
                   # ---------- PAGE 7 · RANKING  (wording: content.R) ----------
                   results = tagList(div(id = "print-source-results",
                                         page_heading("bar-chart-line", TXT$report_heading),
                                         p(class = "dst-hint", paste0(TXT$report_generated, " "), format(Sys.Date(), "%B %d, %Y"),
                                           paste0(" ", TXT$report_generated_rest)),
                                         results_buttons(),
                                         uiOutput("report_summary"),
                                         div(class = "report-intro",
                                             div(class = "report-intro-title", TXT$report_howto_title),
                                             p(text_lines(TXT$report_howto_1)),
                                             p(fill(TXT$report_howto_2, MAX_POSSIBLE, MAX_POSSIBLE)),
                                             p(HTML(TXT$report_howto_reverse)),
                                             p(text_lines(TXT$report_howto_4))
                                         ),
                                         uiOutput("policy_reports"),
                                         div(class = "results-chart-section",
                                             page_heading("bar-chart-line", TXT$report_chart_heading),
                                             p(class = "dst-hint", fill(TXT$report_chart_hint, MAX_POSSIBLE, MAX_POSSIBLE)),
                                             uiOutput("results_board")
                                         )
                   ),
                   div(id = "print-source-onepage", class = "print-source-hidden", uiOutput("onepage_summary"))
                   ),
                   # ---------- PAGE 8 · WHAT TO DO NOW  (wording: content.R) ----------
                   next_steps = tagList(
                     page_heading("flag", TXT$next_heading),
                     p(class = "dst-hint", text_lines(TXT$next_subtitle)),
                     p(text_lines(TXT$next_lead)),
                     tagList(lapply(
                       TXT$next_steps_prompts,
                       function(txt) {
                         div(class = "discuss-item",
                             span(class = "discuss-icon-wrap", bs_icon("chat-left-text")),
                             div(text_lines(txt)))
                       }
                     ))
                   ),
                   # ---------- PAGE 9 · REFERENCES AND CONTACT  (wording: content.R) ----------
                   references = tagList(
                     page_heading("journal-text", TXT$refs_heading),
                     p(class = "dst-hint", TXT$refs_subtitle),
                     div(class = "info-boxes",
                         div(class = "info-box",
                             h3(class = "info-box-title", bs_icon("book"), TXT$refs_box_title),
                             tags$ol(lapply(TXT$refs_list, function(r) tags$li(HTML(r))))),
                         div(class = "info-box",
                             h3(class = "info-box-title", bs_icon("envelope"), TXT$contact_box_title),
                             lapply(TXT$contact_lines, function(l) p(HTML(l)))))
                   )
    )
    
    idx <- match(step, step_ids)
    nav_row <- div(class = "footer-nav",
                   if (idx > 1) actionButton("nav_back", tagList(bs_icon("chevron-left"), TXT$nav_back), class = "btn-outline-secondary") else div(),
                   # Ranking page only: a second Preview & print button between
                   # Back and Next, so it's at the bottom of the report too.
                   if (step == "results") results_buttons(),
                   if (idx < length(step_ids)) {
                     if (step == "example") {
                       # Friendly, eye-catching start button (styled by .btn-start)
                       actionButton("nav_next", tagList(TXT$nav_start, bs_icon("arrow-right-circle-fill")), class = "btn-primary btn-start")
                     } else {
                       actionButton("nav_next", tagList(TXT$nav_next, bs_icon("chevron-right")), class = "btn-primary")
                     }
                   } else div()
    )
    
    div(class = "dst-card", body, nav_row)
  })
}

shinyApp(ui, server)