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

policies <- data.frame(
  id   = c("flavor", "tax", "registry", "t21"),
  name = c("Flavor ban", "ENDS tax (10%)", "ENDS registry", "T21 enforcement"),
  description = c(
    "A flavor ban would stop the sale of any tobacco product with flavors, including menthol.",
    "A tax on ENDS products would increase the price of ENDS products using a tax. The specifics of the tax approach are left up to the state, but we assume that the tax would raise the cost of ENDS products by about 10%.",
    "An ENDS registry would require tobacco retailers to only sell ENDS products that are FDA approved and exist in the registry.",
    "Increasing Tobacco 21 enforcement would increase the number of random inspections conducted to fine tobacco retailers who sell to underage buyers. Tobacco 21 is a federal law that prevents the sale of tobacco to anyone under the age of 21, and most states also have their own, additional T21 policy."
  ),
  # Shown under "Evidence & notes" on the Policy descriptions page. Edit
  # these strings directly to fill them in -- use "\n" for a paragraph
  # break within one policy's text.
  evidence = c(
    "[insert evidence here]",
    "[insert evidence here]",
    "[insert evidence here]",
    "[insert evidence here]"
  ),
  stringsAsFactors = FALSE
)

criteria <- data.frame(
  id = c("data_gap", "other_states", "evidence", "priority_pop",
         "industry_pushback", "preemption", "budget",
         "public_support", "branch_support", "legislature_support", "partners_aligned"),
  name = c(
    "Our state data show a gap in outcomes",
    "Other states have enacted the policy",
    "Existing evidence that the policy works",
    "Addresses needs in priority populations",
    "Likely tobacco industry pushback",
    "Local policy action is preempted",
    "Net budgetary impact",
    "The public's support for the policy",
    "Our branch's support for the policy",
    "The state legislature's support for the policy",
    "Tobacco control partners are aligned"
  ),
  description = c(
    "Extent to which state data indicate a gap between desired and actual tobacco use outcomes. Data could be quantitative or qualitative and be from state or local sources.",
    "Whether or not similar states and localities have experience enacting the policy.",
    "The strength of evidence (quantity and quality) regarding the policy's potential effects on tobacco outcomes across the population.",
    "The policy is focused on needs in priority populations, as defined by your state or the CDC. A focus on priority populations could potentially reduce health inequities.",
    "Likely pushback from the tobacco industry, for example through media campaigns or litigation.",
    "Whether localities are prohibited from enacting stricter tobacco control policies than the state.",
    "The projected net impact of the policy on state or agency budgets and spending (e.g., infrastructure changes, staffing), weighing costs against any savings or new revenue. Rate it higher the larger the expected net cost.",
    "The extent of public support for the policy. This information could be identified through focus groups, surveys, or other routes.",
    "Extent of support from the executive branch for this policy, including departmental leadership and the governor's office.",
    "Legislative support for the policy, whether passed through the legislature or by executive order.",
    "Tobacco control partners are in alignment on the policy issue, including their support and available capacity (staffing, resources) to support implementation and enforcement."
  ),
  category = c(
    "Data and evidence", "Data and evidence", "Data and evidence", "Data and evidence",
    "Logistical/process", "Logistical/process", "Logistical/process",
    "Expected policy support", "Expected policy support", "Expected policy support", "Expected policy support"
  ),
  default_weight = c(12, 3, 18, 18, 1, 7, 4, 7, 8, 13, 9),
  stringsAsFactors = FALSE
)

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
category_colors <- c(
  "Data and evidence"       = "#003594",  # Pitt Royal Blue
  "Logistical/process"      = "#C98A00",  # deepened Pitt Gold (legible as text/border)
  "Expected policy support" = "#770538"   # Pitt Merlot
)

## =========================================================================
## ==========================  SCORING FUNCTION  ===========================
## =========================================================================
## Everything that defines how a policy's score is actually calculated
## lives in this one block: the rating scale, which criteria run backwards,
## the theoretical ceiling, and the pure math itself. Every place elsewhere
## in the app that needs a score -- the Scoring grid, the Results report,
## the boost/drag callouts -- ultimately reads from here; nothing re-derives
## the scoring rules on its own.

# Rating scale: None/Low/Medium/High -> 0/1/2/3. This is the only place
# that mapping is defined; everything else (dropdowns, labels, the backend
# scores-file parser) reads from this same vector.
score_choices <- c("None" = "0", "Low" = "1", "Medium" = "2", "High" = "3")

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

# Small helper: a heading with a Bootstrap icon in front of it (used on every
# page for quicker visual scanning / a less form-like feel).
page_heading <- function(icon_name, text) {
  div(class = "dst-heading", bs_icon(icon_name), h2(text))
}

# One "Preview & print" button for a printable section. `source_id` is the
# id of the element whose contents should be printed (see DST_PRINT_JS below).
# Clicking it opens an on-screen preview of the printout; the preview's
# toolbar has the "Print / save as PDF" button, so what prints always matches
# what the preview shows.
print_buttons <- function(source_id) {
  div(class = "print-actions no-print",
      tags$button(type = "button", class = "btn btn-outline-secondary btn-sm print-btn",
                  onclick = sprintf("DSTPrint.open('#%s', false)", source_id),
                  bs_icon("printer"), "Preview & print"))
}

# ---- Scoring page: dot-plot layout (from the Figma design) -----------------------
# Criteria are shown one group at a time (tabs across the top). Each criterion is a
# card with five stops -- Not rated | None | Low | Medium | High -- and every policy
# is a dot that sits on one stop. Move a dot by dragging it, or select it and click a
# stop, or use the left/right arrow keys. Ratings are reported to the server under
# s_<policy>_<criterion> ("" = not rated, "0".."3"), exactly as before, so the ranking,
# the progress wheel and the "scores missing" check all work unchanged.
SG_STOPS <- c("Not rated", "None", "Low", "Medium", "High")
SG_POLICY <- data.frame(
  id      = c("flavor", "tax", "registry", "t21"),
  compact = c("Flavor ban", "10% tax", "Registry", "T21"),
  short   = c("FB", "ET", "ER", "T21"),
  color   = c("#2865d8", "#8a4fc7", "#16837a", "#c96a27"),
  stringsAsFactors = FALSE
)
SG_GROUP_TEXT <- c(
  "Data and evidence"       = "Strength, relevance, and applicability of the evidence",
  "Logistical/process"      = "Practical and political feasibility of implementation",
  "Expected policy support" = "Likely support from decision-makers, partners, and the public"
)

sg_dot <- function(pid, cid, pos) {
  sp <- SG_POLICY[SG_POLICY$id == pid, ]
  nm <- policies$name[policies$id == pid]
  div(class = "sg-dot", role = "button", tabindex = 0, draggable = "true", title = nm,
      `aria-label` = sprintf("%s: %s. Use the left and right arrow keys to change the score.", nm, SG_STOPS[pos + 1]),
      `data-input` = paste0("s_", pid, "_", cid), `data-criterion` = cid, `data-policy` = pid,
      `data-order` = match(pid, policies$id), `data-pos` = pos, `data-name` = nm,
      span(class = "sg-dot-full", sp$compact),
      span(class = "sg-dot-short", sp$short))
}

# vals: character vector named by policy id; each is "" (not rated) or "0".."3".
sg_card <- function(cid, pols, vals, weight, accent) {
  pos_of <- function(v) if (identical(v, "")) 0L else as.integer(v) + 1L
  cname <- criteria$name[criteria$id == cid]
  stops <- lapply(0:4, function(pos) {
    here <- pols[vapply(pols, function(pid) pos_of(vals[[pid]]) == pos, logical(1))]
    div(class = paste("sg-stop", if (pos == 0) "sg-stop-unrated" else paste0("sg-score-", pos - 1)),
        `data-criterion` = cid, `data-pos` = pos,
        div(class = "sg-stop-label", SG_STOPS[pos + 1], if (pos > 0) tags$b(pos - 1)),
        div(class = "sg-stop-track"),
        div(class = "sg-stop-dots", lapply(here, function(pid) sg_dot(pid, cid, pos))))
  })
  default_text <- "Drag a policy, or select it and choose a score"
  div(class = "sg-card", style = sprintf("border-left-color:%s;", accent),
      div(class = "sg-card-info",
          div(class = "sg-card-title", h3(cname), span(class = "sg-weight", sprintf("Weight %s", weight))),
          p(class = "sg-instruction", `data-default` = default_text, default_text)),
      div(class = "sg-plot", role = "group", `aria-label` = sprintf("Scores for %s", cname), stops))
}

# ---- One-page summary -------------------------------------------------------
# A printable one-page version of the results, laid out like the Figma design.
# It is opened from the Ranking page ("One-page summary" button) in the same
# preview / print window as the full report. Every class name starts with op- so
# its styles (ONEPAGE_CSS, further down) can't clash with the rest of the app.
OP_SHORT <- c(
  data_gap = "State data show a gap", other_states = "Other states have enacted it",
  evidence = "Evidence it works", priority_pop = "Serves priority populations",
  industry_pushback = "Industry pushback", preemption = "Local action preempted",
  budget = "Net budgetary impact", public_support = "Public support",
  branch_support = "Our branch's support", legislature_support = "Legislature's support",
  partners_aligned = "Partners aligned"
)
OP_CATEGORY_CLASS <- c("Data and evidence" = "op-data", "Logistical/process" = "op-process",
                       "Expected policy support" = "op-support")
OP_CATEGORY_LABEL <- c("Data and evidence" = "Data & evidence", "Logistical/process" = "Logistical & process",
                       "Expected policy support" = "Expected policy support")

op_icon <- function(kind) {
  switch(kind,
         report = HTML('<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 19V9M10 19V4M16 19v-7M22 19V2"></path><path d="M2 19h22"></path></svg>'),
         check  = HTML('<svg viewBox="0 0 20 20" aria-hidden="true"><path d="m4 10 4 4 8-9"></path></svg>'),
         alert  = HTML('<svg viewBox="0 0 20 20" aria-hidden="true"><path d="M10 3 2.7 16h14.6L10 3Z"></path><path d="M10 7.5v4M10 14h.01"></path></svg>'))
}
op_rank_badge <- function(rank) tags$span(class = paste("op-rank", if (rank == 1) "op-rank-1"), rank)
op_list <- function(items) tags$div(lapply(items, tags$span))
op_join <- function(x) if (length(x) < 2) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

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
    sprintf("%s is the only policy being compared.", totals$name[1])
  } else if (length(top) > 1) {
    sprintf("%s are tied for first.", op_join(totals$name[top]))
  } else if (close_call) {
    sprintf("%s comes out ahead, but it\u2019s a close call.", totals$name[1])
  } else {
    sprintf("%s comes out ahead.", totals$name[1])
  }
  described <- if (length(top) > 1) top[length(top)] else min(2, n)
  rest <- if (described < n) seq(described + 1, n) else integer(0)
  lede_start <- if (n == 1) {
    list(sprintf("It scored %.2f out of 3 points.", score[1]))
  } else if (length(top) > 1) {
    list(sprintf("They each scored %.2f out of 3 points.", score[1]))
  } else {
    list(totals$name[2], " is ", if (close_call) "just ", tags$strong(sprintf("%.2f points behind", gap)), ".")
  }
  rest_text <- if (length(rest) == 1) {
    sprintf(" %s trails at %.2f.", totals$name[rest], score[rest])
  } else if (length(rest) >= 2) {
    mids <- rest[-length(rest)]
    last <- rest[length(rest)]
    sprintf(" %s, while %s trails at %.2f.",
            paste(sprintf("%s follows at %.2f", totals$name[mids], score[mids]), collapse = ", "),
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
                      op_list(if (nrow(strong) > 0) two(strong) else "Nothing stands out")),
             tags$div(class = "op-signal-list",
                      tags$span(class = "op-signal-icon op-caution", op_icon("alert")),
                      op_list(if (nrow(weak) > 0) two(weak) else "No clear weak spots")))
  })
  
  crit_note <- if (n_criteria == nrow(criteria)) {
    sprintf("Based on %d criteria and team-set weights.", n_criteria)
  } else {
    sprintf("Based on %d of %d criteria and team-set weights.", n_criteria, nrow(criteria))
  }
  left_note <- if (length(left_out) > 0) {
    sprintf(" Not compared because your state already has %s: %s.",
            if (length(left_out) == 1) "it" else "them", paste(left_out, collapse = ", "))
  } else ""
  today <- sub(" 0", " ", format(Sys.Date(), "%B %d, %Y"))
  
  tags$article(
    class = "onepage op-sheet",
    tags$header(class = "op-header",
                tags$div(class = "op-brand", tags$span(class = "op-brand-mark", op_icon("report")),
                         tags$strong("Tobacco Policy DST")),
                tags$div(class = "op-meta", tags$span("Decision Analysis"), tags$strong(today))),
    tags$section(class = "op-hero",
                 tags$p(class = "op-eyebrow", "At a glance"),
                 tags$h1(headline),
                 tags$p(class = "op-lede", lede_start, rest_text)),
    tags$section(class = "op-comparison", `aria-label` = "How the policies compare",
                 tags$div(class = "op-section-heading",
                          tags$div(tags$p(class = "op-eyebrow", "Weighted results"), tags$h2("How the policies compare")),
                          tags$span(class = "op-maximum", sprintf("Maximum score \u00b7 %.2f", MAX_POSSIBLE))),
                 tags$div(class = "op-chart", bar_rows,
                          tags$div(class = "op-axis", tags$span("0"), tags$span("1"), tags$span("2"), tags$span("3"))),
                 tags$div(class = "op-legend",
                          lapply(names(OP_CATEGORY_CLASS), function(cat)
                            tags$span(tags$i(class = OP_CATEGORY_CLASS[[cat]]), OP_CATEGORY_LABEL[[cat]])))),
    tags$section(class = "op-signals", `aria-label` = "What stands out for each option",
                 tags$div(class = "op-section-heading op-signals-heading",
                          tags$div(tags$p(class = "op-eyebrow", "Policy signals"), tags$h2("What stands out for each option")),
                          tags$p("Highest and lowest contributing criteria")),
                 tags$div(class = "op-signal-table",
                          tags$div(class = "op-signal-head", tags$span("Policy"), tags$span("Strongest on"), tags$span("Weakest on")),
                          signal_rows)),
    tags$section(class = "op-discussion",
                 tags$div(class = "op-discussion-intro", tags$span(class = "op-discussion-number", "3"),
                          tags$div(tags$p(class = "op-eyebrow", "For the meeting"), tags$h2("Questions to discuss"))),
                 tags$ol(tags$li("Do these rankings match your gut sense? If not, why not?"),
                         tags$li("Which ratings were estimates rather than grounded in evidence?"),
                         tags$li("Who else should weigh in before this becomes a recommendation?"))),
    tags$footer(class = "op-footer",
                tags$p(tags$strong("How scores were calculated. "), crit_note,
                       " Ratings run from None to High, producing a score out of 3 points. Lower ratings are better for industry pushback, local preemption, and net budgetary impact.",
                       left_note),
                tags$span("Policy comparison \u00b7 01"))
  )
}

# The Ranking page has two buttons: the full report and the one-page summary.
results_buttons <- function() {
  div(class = "print-actions no-print",
      tags$button(type = "button", class = "btn btn-outline-secondary btn-sm print-btn",
                  onclick = "DSTPrint.open('#print-source-results', false)",
                  bs_icon("printer"), "Preview & print"),
      tags$button(type = "button", class = "btn btn-outline-secondary btn-sm print-btn",
                  onclick = "DSTPrint.open('#print-source-onepage', false)",
                  bs_icon("file-earmark-text"), "One-page summary"))
}

# ---- Jargon glossary -------------------------------------------------
# Wraps the first occurrence of a known acronym in a block of text with a
# dotted-underline <abbr>, so hovering (or tapping, on touch devices that
# support it) shows a plain-language definition right where the term first
# appears, instead of sending someone to go look it up.
GLOSSARY <- list(
  "ENDS" = "Electronic Nicotine Delivery Systems \u2014 vapes, e-cigarettes, and similar devices.",
  "T21"  = "Tobacco 21 \u2014 the law setting the minimum legal sales age for tobacco products at 21."
)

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
  parts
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

step_ids    <- c("intro", "example", "policy_desc", "criteria", "weights", "scoring", "results", "next_steps")
step_labels <- c("Introduction", "Example use case", "Policy descriptions", "Criteria", "Weights", "Scoring", "Ranking", "What to do now")

# The pop-up shown the first time someone moves on from the Criteria, Weights or
# Scoring page. Keyed by the step they are moving TO.
TRANSITION_MSG <- c(
  weights = "Nice job! Next up: deciding how much each criterion matters.",
  scoring = "Great! Only scoring left to go!",
  results = "Well done! Now we can see how the policies compare!"
)

# "What you'll do next" timeline on the Introduction page. Each entry maps
# to a real step, so clicking it jumps straight there.
intro_timeline <- list(
  list(step = "example",     label = "See how the tool works with a walkthrough example"),
  list(step = "policy_desc", label = "Read the four policy options"),
  list(step = "criteria",    label = "Choose which criteria matter in your state"),
  list(step = "weights",     label = "Weigh those criteria by importance"),
  list(step = "scoring",     label = "Score each policy, criterion by criterion"),
  list(step = "results",     label = "Review the ranked results")
)


# ---- Print preview: client-side script + styles ---------------------------
# DSTPrint.open(selector, autoPrint) copies the chosen section into a
# full-screen preview "sheet" (stripping ids, click handlers, and anything
# marked .no-print, and expanding collapsed breakdowns). While the preview is
# open, the print stylesheet hides the rest of the app so only the sheet
# prints. autoPrint = TRUE also starts the browser print dialog right away.
DST_PRINT_JS <- "
window.DSTPrint = (function() {
  var overlay = null;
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
    bar.appendChild(mk('span', 'pp-title', 'Print preview'));
    var pbtn = mk('button', 'btn btn-light btn-sm', 'Print / save as PDF');
    pbtn.type = 'button';
    pbtn.onclick = function() { window.print(); };
    var cbtn = mk('button', 'btn btn-outline-light btn-sm', 'Close');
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

DST_PRINT_CSS <- "
.policy-report-details { margin-top: 12px; }
.policy-report-details > summary {
  cursor: pointer; font-weight: 600; color: #003594; padding: 6px 0;
}
.policy-report-details > summary:hover { text-decoration: underline; }

.print-source-hidden { display: none; }
.score-grid-scroll [data-group]:not([data-revealed='1']) { display: none; }
.score-group-label { margin-top: 14px; scroll-margin-top: 70px; }

/* Scoring: finished groups fade back (hover or focus brings them forward again); the current group stands out */
.score-grid-scroll .group-done { opacity: 0.4; transition: opacity 0.3s; }
.score-grid-scroll .group-done:hover, .score-grid-scroll .group-done:focus-within { opacity: 1; }
.score-grid-scroll .score-row.group-current { background: rgba(255, 184, 28, 0.08); }

/* Scoring scale: one scale per criterion, one draggable marker per policy */
.pol-scale-header { display: grid; grid-template-columns: repeat(5, 1fr); text-align: center; }
.pol-scale-header div { font-size: 12px; font-weight: 600; color: #475569; }
.pol-scale-header div:first-child { font-weight: 400; font-style: italic; color: #6b7280; }
.pol-scale { position: relative; display: grid; grid-template-columns: repeat(5, 1fr); }
.pol-scale::before { content: ''; position: absolute; top: 8px; left: 10%; right: 10%; height: 2px; background: #cbd5e1; }
.scale-col {
  position: relative; min-height: 48px; padding: 18px 3px 6px;
  display: flex; flex-direction: column; align-items: center; gap: 4px;
  border-left: 1px dashed #d9dee8;
}
.scale-col:first-child { border-left: 0; }
.scale-col::before {
  content: ''; position: absolute; top: 4px; left: 50%; width: 9px; height: 9px;
  margin-left: -4px; border-radius: 50%; background: #003594; box-sizing: border-box;
}
.scale-col.col-unrated::before { background: #fff; border: 2px solid #9aa5b5; }
.scale-col.drop-target { background: rgba(0, 53, 148, 0.08); }
.pol-chip {
  padding: 3px 10px; border-radius: 999px; font-size: 12px; font-weight: 600; line-height: 1.3;
  white-space: nowrap; cursor: grab; user-select: none; -webkit-user-select: none; touch-action: none;
  box-shadow: 0 1px 2px rgba(0, 0, 0, 0.3);
}
.col-unrated .pol-chip { outline: 2px dashed #9aa5b5; outline-offset: 1px; }
.pol-chip.dragging { cursor: grabbing; position: relative; z-index: 50; box-shadow: 0 4px 10px rgba(0, 0, 0, 0.35); }
.pol-chip:focus-visible { outline: 3px solid #FFB81C; outline-offset: 2px; }
.print-actions { display: flex; gap: 8px; flex-wrap: wrap; margin: 12px 0 16px; }

#print-preview {
  position: fixed; top: 0; left: 0; right: 0; bottom: 0; z-index: 2000;
  background: rgba(15, 23, 42, 0.72); display: flex; flex-direction: column;
}
#print-preview .pp-toolbar {
  display: flex; align-items: center; gap: 10px; padding: 10px 16px;
  background: #00205B; color: #fff;
}
#print-preview .pp-title { font-weight: 600; margin-right: auto; }
#print-preview .pp-scroll { flex: 1; overflow: auto; padding: 24px 12px; }
#print-preview .pp-sheet {
  background: #fff; color: #1f2937; max-width: 8.5in; margin: 0 auto;
  padding: 0.5in; box-shadow: 0 6px 30px rgba(0, 0, 0, 0.35);
}
#print-preview .pp-card {
  max-width: none !important; margin: 0 !important; padding: 0 !important;
  border: 0 !important; box-shadow: none !important; background: transparent !important;
}
#print-preview summary { display: none; }
#print-preview .pp-sheet.pp-flat { padding: 0; max-width: 940px; background: transparent; box-shadow: none; }

.footer-nav .print-actions { margin: 0; justify-content: center; }
.weights-actions { margin: 4px 0 12px; }

/* Category colour line on the left edge of Weights and Scoring rows. The colour is set per row
   (border-left-color); the rounded corners make the line curve in slightly at the top and bottom. */
.accent-line { border-left: 4px solid transparent; border-radius: 8px; padding-left: 10px; }

/* The start button on the Example use case page: bright, friendly, hard to miss */
.btn.btn-start {
  display: inline-flex; align-items: center; gap: 10px; padding: 12px 26px;
  background: #FFB81C; color: #00205B; border: 0; border-radius: 999px;
  font-size: 17px; font-weight: 700;
  box-shadow: 0 6px 18px rgba(255, 184, 28, 0.45);
  transition: transform 0.15s ease, box-shadow 0.15s ease, background-color 0.15s ease;
  animation: start-glow 2.4s ease-in-out infinite;
}
.btn.btn-start:hover, .btn.btn-start:focus { background: #FFC83D; color: #00205B; transform: translateY(-2px) scale(1.04); box-shadow: 0 10px 26px rgba(255, 184, 28, 0.7); }
.btn.btn-start:active { background: #F2AA0A; color: #00205B; transform: translateY(0) scale(0.98); }
.btn.btn-start svg { width: 1.3em; height: 1.3em; animation: start-nudge 1.2s ease-in-out infinite; }
@keyframes start-glow { 0%, 100% { box-shadow: 0 6px 18px rgba(255, 184, 28, 0.45); } 50% { box-shadow: 0 6px 28px rgba(255, 184, 28, 0.85); } }
@keyframes start-nudge { 0%, 100% { transform: translateX(0); } 50% { transform: translateX(4px); } }
@media (prefers-reduced-motion: reduce) { .btn.btn-start, .btn.btn-start svg { animation: none; } }

/* Progress wheel (top-right corner) and pop-up cheer */
.progress-corner {
  position: fixed; top: 12px; right: 16px; z-index: 1500; display: flex; flex-direction: column;
  align-items: center; gap: 2px; background: #fff; border-radius: 14px; padding: 6px 10px 5px;
  box-shadow: 0 2px 10px rgba(0, 0, 0, 0.15);
}
.progress-ring { width: 48px; height: 48px; border-radius: 50%; display: flex; align-items: center; justify-content: center; }
.progress-ring-inner {
  width: 36px; height: 36px; border-radius: 50%; background: #fff; color: #00205B;
  display: flex; align-items: center; justify-content: center; font-size: 12px; font-weight: 700;
}
.progress-caption { font-size: 11px; color: #475569; white-space: nowrap; }
#dst-cheer {
  position: fixed; left: 50%; top: 44%; z-index: 3000;
  display: flex; flex-direction: column; align-items: center; gap: 14px;
  min-width: 300px; max-width: min(84vw, 560px); padding: 30px 44px 34px; overflow: hidden; text-align: center;
  background: #ffffff; color: #00205B; border-radius: 26px;
  box-shadow: 0 24px 70px rgba(0, 32, 91, 0.35), 0 0 0 100vmax rgba(0, 32, 91, 0.14);
  opacity: 0; pointer-events: none; transform: translate(-50%, -46%) scale(0.88);
  transition: opacity 0.3s ease, transform 0.45s cubic-bezier(0.34, 1.56, 0.64, 1);
}
#dst-cheer.show { opacity: 1; transform: translate(-50%, -50%) scale(1); }
#dst-cheer.show { pointer-events: auto; cursor: pointer; }
#dst-cheer .cheer-close { position: absolute; top: 10px; right: 18px; font-size: 28px; line-height: 1; color: #94a3b8; }
#dst-cheer:hover .cheer-close { color: #00205B; }
#dst-cheer .cheer-icon {
  display: grid; place-items: center; width: 60px; height: 60px; border-radius: 50%;
  background: #FFB81C; color: #00205B; font-size: 30px; font-weight: 700;
  box-shadow: 0 0 0 8px rgba(255, 184, 28, 0.25);
}
#dst-cheer.show .cheer-icon { animation: cheer-pop 0.5s cubic-bezier(0.34, 1.56, 0.64, 1); }
#dst-cheer .cheer-text { font-size: 26px; font-weight: 700; line-height: 1.3; }
#dst-cheer .cheer-timer { position: absolute; left: 0; bottom: 0; width: 100%; height: 5px; background: #FFB81C; transform-origin: left; transform: scaleX(0); }
#dst-cheer.show .cheer-timer { animation: cheer-timer 2.8s linear forwards; }
@keyframes cheer-pop { 0% { transform: scale(0.4); } 100% { transform: scale(1); } }
@keyframes cheer-timer { from { transform: scaleX(1); } to { transform: scaleX(0); } }
@media (max-width: 600px) { #dst-cheer { min-width: 0; padding: 22px 26px 26px; } #dst-cheer .cheer-text { font-size: 20px; } }
.toc-step.locked { opacity: 0.45; cursor: not-allowed; }

/* Policy descriptions page: the already have this policy question */
.policy-have { display: flex; align-items: center; gap: 14px; flex-wrap: wrap; margin-top: 12px; }
.policy-have .form-group { margin-bottom: 0; }
.policy-have-q { font-weight: 600; }
.policy-card.policy-removed .pname, .policy-card.policy-removed .pdesc { opacity: 0.55; }
.policy-removed-note { margin-top: 8px; font-size: 13px; font-style: italic; color: #8a5a00; }

@media print { #dst-cheer, .progress-corner { display: none !important; } }

@page { margin: 0.6in; }
@media print {
  /* Always print background colors (bars, badges, tinted boxes), even when the
     print dialog's Background graphics option is off. */
  *, *::before, *::after {
    -webkit-print-color-adjust: exact !important; print-color-adjust: exact !important;
  }
  .no-print { display: none !important; }
  .policy-report-details > summary { display: none; }
  .policy-report-details > *:not(summary) { display: block !important; }
  body.print-preview-open > *:not(#print-preview) { display: none !important; }
  html, body { height: auto !important; overflow: visible !important; display: block !important; }
  #print-preview { position: static; background: none; display: block; }
  #print-preview .pp-toolbar { display: none !important; }
  #print-preview .pp-scroll { overflow: visible; padding: 0; }
  #print-preview .pp-sheet { max-width: none; padding: 0; box-shadow: none; }
  #print-preview, #print-preview * {
    -webkit-print-color-adjust: exact; print-color-adjust: exact;
  }
  #print-preview .policy-report-card { break-inside: avoid; }
}
"

ONEPAGE_CSS <- "
/* ---- One-page summary (scoped: everything starts with .onepage or .op-) ---- */
.onepage { font-family: 'DM Sans', sans-serif; color: #193246; font-synthesis: none; page: onepage; }
.onepage, .onepage * { box-sizing: border-box; }
:where(.onepage) :is(h1, h2, p) { margin: 0; }
.op-sheet { width: min(900px, 100%); min-height: 1165px; margin: 0 auto; padding: 44px 54px 34px; background: #fcfdfb; box-shadow: 0 18px 60px rgb(27 43 56 / 14%); }
.op-header, .op-section-heading, .op-signal-head, .op-signal-row, .op-footer { display: flex; align-items: center; justify-content: space-between; }
.op-header { padding-bottom: 17px; background: #ffffff; border-bottom: 1px solid #d3dcde; }
.op-brand { display: flex; gap: 10px; align-items: center; }
.op-brand-mark { display: grid; width: 30px; height: 30px; place-items: center; color: #ffffff; background: #1d596b; border-radius: 50%; }
.op-brand-mark svg { width: 15px; fill: none; stroke: currentColor; stroke-linecap: round; stroke-linejoin: round; stroke-width: 1.7; }
.op-brand strong { color: #254b5e; font-size: 12.5px; letter-spacing: 0.11em; text-transform: uppercase; }
.op-meta { display: grid; gap: 2px; text-align: right; }
.op-meta span { color: #6e7e84; font-size: 11px; }
.op-meta strong { color: #52666f; font-size: 12px; }
.op-hero { padding: 27px 0 24px; }
.op-eyebrow { margin: 0 0 7px; color: #9a6a1a; font-size: 11px; font-weight: 700; letter-spacing: 0.14em; text-transform: uppercase; }
.onepage h1 { max-width: 610px; color: #12364a; font-family: 'Newsreader', serif; font-size: 34px; font-weight: 600; letter-spacing: -0.018em; line-height: 1.03; }
.op-lede { max-width: 660px; margin-top: 10px; color: #55646c; font-size: 13.5px; line-height: 1.5; }
.op-lede strong { color: #304d5b; }
.op-comparison { padding: 22px 24px 18px; background: #ffffff; border: 1px solid rgb(244, 223, 177); }
.op-section-heading { align-items: flex-end; }
.op-section-heading h2, .op-discussion h2 { color: #173b4e; font-family: 'Newsreader', serif; font-size: 22px; font-weight: 600; line-height: 1; }
.op-maximum { color: #6c797e; font-size: 11px; }
.op-chart { margin-top: 17px; }
.op-bar-row { display: grid; grid-template-columns: 28px 152px 1fr 46px; gap: 10px; align-items: center; min-height: 34px; }
.op-rank { display: grid; width: 23px; height: 23px; place-items: center; color: #486776; background: #dce7eb; border-radius: 50%; font-size: 11px; font-weight: 700; }
.op-rank-1 { color: #ffffff; background: #276e8d; }
.op-bar-name { color: #314b59; font-size: 12.5px; font-weight: 600; }
.op-bar-track { height: 13px; overflow: hidden; background: #e1e6e4; border-radius: 2px; }
.op-bar-stack { display: flex; height: 100%; }
.op-bar-segment + .op-bar-segment { border-left: 1px solid #ffffff; }
.op-data { background: #1f5fa8; }
.op-process { background: #c18a19; }
.op-support { background: #8c2857; }
.op-bar-score { color: #244352; font-family: 'Newsreader', serif; font-size: 18px; font-weight: 600; text-align: right; }
.op-axis { display: flex; justify-content: space-between; margin: 2px 56px 0 200px; color: #76838a; font-size: 10.5px; }
.op-legend { display: flex; gap: 20px; margin: 12px 0 0 190px; color: #55646c; font-size: 11px; }
.op-legend span { display: inline-flex; gap: 5px; align-items: center; }
.op-legend i { width: 10px; height: 10px; border-radius: 2px; }
.op-signals { margin-top: 24px; }
.op-signals-heading > p { color: #6c797e; font-size: 11px; }
.op-signal-table { margin-top: 12px; border-top: 1px solid #cdd7d9; }
.op-signal-head, .op-signal-row { display: grid; grid-template-columns: 1.05fr 1.2fr 1.2fr; }
.op-signal-head { min-height: 31px; color: #6c797f; font-size: 10px; font-weight: 700; letter-spacing: 0.08em; text-transform: uppercase; }
.op-signal-head span, .op-signal-row > div { padding: 6px 13px; }
.op-signal-head span:first-child, .op-signal-row > div:first-child { padding-left: 4px; }
.op-signal-row { min-height: 61px; border-top: 1px solid #e0e5e5; }
.op-signal-row > div + div { border-left: 1px solid #e3e7e7; }
.op-policy-cell { display: flex; gap: 9px; align-items: center; }
.op-policy-cell strong { color: #314d5b; font-size: 12.5px; }
.op-signal-list { display: flex; gap: 8px; align-items: center; }
.op-signal-list > div { display: grid; gap: 4px; color: #44565f; font-size: 11.5px; }
.op-signal-icon { display: grid; width: 19px; height: 19px; flex: 0 0 auto; place-items: center; border-radius: 50%; }
.op-signal-icon svg { width: 11px; fill: none; stroke: currentColor; stroke-linecap: round; stroke-linejoin: round; stroke-width: 1.8; }
.op-signal-icon.op-positive { color: #3d7968; background: #e7f1ed; }
.op-signal-icon.op-caution { color: #a06d18; background: #f6ecd9; }
.op-discussion { display: grid; grid-template-columns: 220px 1fr; gap: 25px; align-items: center; margin-top: 24px; padding: 17px 20px; background: #f5efe4; border-left: 3px solid #bd8a30; }
.op-discussion-intro { display: flex; gap: 12px; align-items: center; }
.op-discussion-number { display: grid; width: 36px; height: 36px; flex: 0 0 auto; place-items: center; color: #ffffff; background: #b98327; border-radius: 50%; font-family: 'Newsreader', serif; font-size: 19px; }
.op-discussion h2 { font-size: 18px; }
.op-discussion ol { display: grid; gap: 7px; margin: 0; padding-left: 19px; color: #474f51; font-size: 11.5px; line-height: 1.35; }
.op-discussion li::marker { color: #9d711f; font-weight: 700; }
.op-footer { gap: 35px; align-items: flex-end; margin-top: 23px; padding-top: 13px; color: #7a878c; border-top: 1px solid #d7dede; }
.op-footer p { max-width: 640px; font-size: 10px; line-height: 1.45; }
.op-footer strong { color: #556a74; }
.op-footer > span { flex: 0 0 auto; font-size: 9.5px; font-weight: 700; letter-spacing: 0.05em; text-transform: uppercase; }

/* Printing: a named page so only this sheet is full-bleed letter size */
@page onepage { size: letter portrait; margin: 0; }
@media print {
  .op-sheet { width: 100%; min-height: 0; padding: 0.1in 0.2in; box-shadow: none; }
  @supports (page: onepage) {
    .op-sheet { width: 8.5in; min-height: 11in; padding: 0.42in 0.52in 0.3in; }
    .op-hero { padding: 20px 0 16px; }
    .op-signals, .op-discussion { margin-top: 16px; }
    .op-footer { margin-top: 16px; }
  }
}
"

SG_CSS <- "
/* ---- Scoring page dot plot (Figma layout): everything starts with sg- ---- */
.sg-root { --sg-line: #dfe5ec; color: #12253f; margin-top: 4px; }
.sg-root *, .sg-root *::before, .sg-root *::after { box-sizing: border-box; }
.sg-kicker { display: block; margin-bottom: 5px; color: #3971b6; font-size: 0.78rem; font-weight: 700; letter-spacing: 0.13em; text-transform: uppercase; }
.sg-tabs { display: grid; grid-auto-flow: column; grid-auto-columns: 1fr; gap: 8px; margin-bottom: 14px; padding: 6px; border: 1px solid var(--sg-line); border-radius: 14px; background: rgba(255, 255, 255, 0.76); }
.sg-tab { display: grid; grid-template-columns: auto 1fr auto; align-items: center; gap: 11px; padding: 12px 14px; border: 0; border-radius: 10px; color: #66788f; text-align: left; background: transparent; }
.sg-tab:hover:not(.locked) { background: #f4f7fa; }
.sg-tab.active { color: #14365f; background: #e9f1fb; box-shadow: inset 0 0 0 1px #d7e5f5; }
.sg-tab.locked { opacity: 0.5; cursor: not-allowed; }
.sg-tab-num, .sg-tab-check { display: grid; place-items: center; border-radius: 50%; }
.sg-tab-num { width: 32px; height: 32px; border: 1px solid #cdd8e5; font-size: 0.88rem; font-weight: 700; }
.sg-tab.active .sg-tab-num { border-color: #2e70ba; color: #fff; background: #2e70ba; }
.sg-tab strong, .sg-tab small { display: block; }
.sg-tab strong { font-size: 0.98rem; }
.sg-tab small { margin-top: 2px; color: #7d8da0; font-size: 0.8rem; }
.sg-tab-check { display: none; width: 23px; height: 23px; color: #fff; font-size: 0.82rem; background: #4c9a87; }
.sg-tab.done .sg-tab-check { display: grid; }
.sg-key { display: flex; align-items: center; flex-wrap: wrap; gap: 8px 20px; margin-bottom: 14px; padding: 13px 18px; border: 1px solid var(--sg-line); border-radius: 14px; background: #fff; box-shadow: 0 8px 22px rgba(29, 52, 80, 0.05); }
.sg-key-title .sg-kicker { margin-bottom: 3px; }
.sg-key-title p { margin: 0; color: #7d8da0; font-size: 0.8rem; }
.sg-key-list { display: flex; flex-wrap: wrap; align-items: center; gap: 8px 14px; }
.sg-key-item { display: flex; align-items: center; gap: 6px; white-space: nowrap; }
.sg-key-item strong { font-size: 0.88rem; }
.sg-mono { display: grid; width: 34px; height: 34px; place-items: center; border: 2px solid #000; border-radius: 50%; color: #000; background: #d9dde3; font-size: 0.72rem; font-weight: 700; }
.sg-panel { padding: 24px; border: 1px solid var(--sg-line); border-radius: 16px; background: #fff; box-shadow: 0 10px 28px rgba(29, 52, 80, 0.06); }
.sg-panel[hidden] { display: none; }
.sg-panel-head { display: flex; align-items: flex-end; justify-content: space-between; gap: 24px; padding-bottom: 18px; border-bottom: 1px solid #e3e8ee; }
.sg-panel-head h2 { margin: 4px 0 3px; color: #163454; font-size: 1.7rem; letter-spacing: -0.03em; }
.sg-panel-head p { margin: 0; color: #6b7b8f; font-size: 0.92rem; }
.sg-scale-key { display: flex; flex-wrap: wrap; justify-content: flex-end; gap: 6px 14px; color: #657588; font-size: 0.8rem; }
.sg-scale-key span { display: inline-flex; align-items: center; gap: 4px; }
.sg-key-dot { width: 10px; height: 10px; border-radius: 50%; }
.sg-bg-unrated { background: #fff; border: 1px dashed #aeb9c5; }
.sg-bg-0 { background: #aeb9c5; }
.sg-bg-1 { background: #78a2d4; }
.sg-bg-2 { background: #3d7dc5; }
.sg-bg-3 { background: #12589d; }
.sg-card-list { display: flex; flex-direction: column; gap: 13px; margin-top: 18px; }
.sg-card { display: grid; grid-template-columns: minmax(200px, 0.6fr) minmax(440px, 1.8fr); overflow: hidden; border: 1px solid var(--sg-line); border-left: 4px solid #c9d3df; border-radius: 12px; background: #fff; }
.sg-card-info { display: flex; flex-direction: column; justify-content: space-between; padding: 16px 17px; border-right: 1px solid var(--sg-line); }
.sg-card-title { display: flex; align-items: flex-start; justify-content: space-between; gap: 10px; }
.sg-card-title h3 { margin: 0; color: #263d58; font-size: 1.02rem; font-weight: 600; line-height: 1.35; }
.sg-weight { flex: 0 0 auto; padding: 5px 9px; border-radius: 6px; color: #88641c; font-size: 0.76rem; font-weight: 700; background: #fff3d3; }
.sg-instruction { margin: 10px 0 0; color: #738294; font-size: 0.8rem; }
.sg-plot { display: grid; min-width: 0; grid-template-columns: repeat(5, minmax(86px, 1fr)); padding: 0 8px; }
.sg-stop { position: relative; display: flex; min-width: 0; flex-direction: column; align-items: center; padding: 10px 4px 8px; border-radius: 8px; cursor: pointer; }
.sg-stop:hover, .sg-stop.drag-over { background: #edf5fd; }
.sg-stop-unrated { margin: 6px 4px; border: 1px dashed #c9d3df; background: #fafbfc; --zone: #c9d3df; }
.sg-stop-label { color: #5f6f84; font-size: 0.82rem; font-weight: 600; text-align: center; }
.sg-stop-label b { margin-left: 3px; color: #8493a5; font-size: 0.72rem; }
.sg-stop-track { position: relative; width: 100%; height: 22px; }
.sg-stop-track::before { content: ''; position: absolute; top: 10px; left: 0; right: 0; height: 2px; background: #d7e0e9; }
.sg-score-0 .sg-stop-track::before { left: 50%; }
.sg-score-3 .sg-stop-track::before { right: 50%; }
.sg-stop-unrated .sg-stop-track::before { display: none; }
.sg-stop-track::after { content: ''; position: absolute; top: 5px; left: 50%; width: 12px; height: 12px; margin-left: -6px; border: 3px solid #fff; border-radius: 50%; background: var(--zone, #aeb9c5); box-shadow: 0 0 0 1px var(--zone, #aeb9c5); }
.sg-stop-unrated .sg-stop-track::after { background: #fff; }
.sg-score-0 { --zone: #aeb9c5; }
.sg-score-1 { --zone: #78a2d4; }
.sg-score-2 { --zone: #3d7dc5; }
.sg-score-3 { --zone: #12589d; }
.sg-stop-dots { display: flex; width: 100%; min-height: 68px; flex-wrap: wrap; align-content: flex-start; justify-content: center; gap: 4px; }
.sg-dot { cursor: grab; border-radius: 99px; outline: none; }
.sg-dot-full, .sg-dot-short { display: inline-grid; height: 31px; place-items: center; border: 2px solid #000; color: #000; background: #d9dde3; font-size: 0.8rem; font-weight: 700; box-shadow: 0 2px 4px rgba(0, 0, 0, 0.2); transition: transform 140ms ease, box-shadow 140ms ease; }
.sg-dot-full { min-width: 48px; padding: 0 10px; border-radius: 99px; white-space: nowrap; }
.sg-dot-short { display: none; width: 31px; border-radius: 50%; }
.sg-dot:hover .sg-dot-full, .sg-dot:hover .sg-dot-short { transform: translateY(-2px) scale(1.06); }
.sg-dot.selected .sg-dot-full, .sg-dot.selected .sg-dot-short { background: #c5cad2; box-shadow: 0 0 0 3px #FFB81C, 0 2px 6px rgba(0, 0, 0, 0.25); }
.sg-dot:focus-visible .sg-dot-full, .sg-dot:focus-visible .sg-dot-short { outline: 3px solid #FFB81C; outline-offset: 2px; }
.sg-dot.dragging { opacity: 0.35; }
.sg-foot { display: grid; grid-template-columns: 1fr auto 1fr; align-items: center; margin-top: 22px; }
.sg-foot > span { color: #738294; font-size: 0.86rem; }
.sg-foot .btn { font-size: 0.92rem; font-weight: 600; }
.sg-foot .sg-next { justify-self: end; }
.sg-foot .sg-next.ready { animation: start-glow 2.4s ease-in-out infinite; }
@media (max-width: 1000px) {
  .sg-card { grid-template-columns: 1fr; }
  .sg-card-info { border-right: 0; border-bottom: 1px solid var(--sg-line); }
  .sg-tabs { grid-auto-flow: row; }
  .sg-panel-head { display: block; }
  .sg-scale-key { justify-content: flex-start; margin-top: 12px; }
}
"

ui <- page_fillable(
  theme = bs_theme(version = 5, primary = "#003594", base_font = font_google("Inter")),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "www/styles.css"),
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
    tags$style(HTML(DST_PRINT_CSS)),
    tags$style(HTML(ONEPAGE_CSS)),
    tags$style(HTML(SG_CSS)),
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
          var done = !panel.querySelector('.sg-stop-unrated .sg-dot');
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
          window.dstCheer(left === 0
            ? 'All groups rated. Great work, you are ready for the ranking!'
            : 'Nice work! ' + name + ' is done. ' + left + (left === 1 ? ' group' : ' groups') + ' to go.');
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
      // Scoring page dot plot. Move a policy dot by dragging it onto a stop, or select
      // it and click a stop, or use the left/right arrow keys. Each move reports the
      // rating to the server: '' = Not rated, otherwise '0'..'3' for None..High.
      (function() {
        var LABELS = ['Not rated', 'None', 'Low', 'Medium', 'High'];
        var selected = null, dragging = null;
        
        function cardOf(el) { return el ? el.closest('.sg-card') : null; }
        function setInstruction(card, text) {
          var p = card ? card.querySelector('.sg-instruction') : null;
          if (p) p.textContent = text || p.getAttribute('data-default');
        }
        function select(dot) {
          if (selected) { selected.classList.remove('selected'); setInstruction(cardOf(selected)); }
          selected = dot;
          if (dot) {
            dot.classList.add('selected');
            setInstruction(cardOf(dot), 'Choose a score for ' + dot.getAttribute('data-name'));
          }
        }
        function report(dot, pos) {
          if (window.Shiny && Shiny.setInputValue) {
            Shiny.setInputValue(dot.getAttribute('data-input'), pos === 0 ? '' : String(pos - 1));
          }
        }
        function place(dot, stop, send) {
          var holder = stop.querySelector('.sg-stop-dots');
          holder.appendChild(dot);
          var kids = Array.prototype.slice.call(holder.querySelectorAll('.sg-dot'));
          kids.sort(function(a, b) { return (+a.getAttribute('data-order')) - (+b.getAttribute('data-order')); });
          kids.forEach(function(k) { holder.appendChild(k); });
          var pos = parseInt(stop.getAttribute('data-pos'), 10);
          dot.setAttribute('data-pos', pos);
          dot.setAttribute('aria-label', dot.getAttribute('data-name') + ': ' + LABELS[pos] + '. Use the left and right arrow keys to change the score.');
          if (send) report(dot, pos);
        }
        function sameRow(stop, dot) { return stop && dot && stop.getAttribute('data-criterion') === dot.getAttribute('data-criterion'); }
        
        // --- group tabs ---
        window.DSTShowGroup = function(i) {
          var panels = document.querySelectorAll('.sg-panel');
          var tabs = document.querySelectorAll('.sg-tab');
          if (!panels.length) return;
          i = Math.max(0, Math.min(panels.length - 1, i));
          panels.forEach(function(p, k) { p.hidden = (k !== i); });
          tabs.forEach(function(t, k) { t.classList.toggle('active', k === i); });
          window.DSTActive = i;
          select(null);
        };
        
        // --- dragging with the mouse ---
        document.addEventListener('dragstart', function(e) {
          var dot = e.target.closest ? e.target.closest('.sg-dot') : null;
          if (!dot) return;
          dragging = dot;
          dot.classList.add('dragging');
          e.dataTransfer.effectAllowed = 'move';
          try { e.dataTransfer.setData('text/plain', dot.getAttribute('data-input')); } catch (err) {}
        });
        document.addEventListener('dragend', function() {
          if (dragging) dragging.classList.remove('dragging');
          dragging = null;
          document.querySelectorAll('.sg-stop.drag-over').forEach(function(s) { s.classList.remove('drag-over'); });
        });
        document.addEventListener('dragover', function(e) {
          var stop = e.target.closest ? e.target.closest('.sg-stop') : null;
          if (!sameRow(stop, dragging)) return;
          e.preventDefault();
          e.dataTransfer.dropEffect = 'move';
          stop.classList.add('drag-over');
        });
        document.addEventListener('dragleave', function(e) {
          var stop = e.target.closest ? e.target.closest('.sg-stop') : null;
          if (stop) stop.classList.remove('drag-over');
        });
        document.addEventListener('drop', function(e) {
          var stop = e.target.closest ? e.target.closest('.sg-stop') : null;
          if (!sameRow(stop, dragging)) return;
          e.preventDefault();
          stop.classList.remove('drag-over');
          var dot = dragging;
          select(null);
          place(dot, stop, true);
        });
        
        // --- clicking: select a dot then a stop; tabs; previous / next group ---
        document.addEventListener('click', function(e) {
          var t = e.target.closest ? e.target : null;
          if (!t) return;
          var dot = t.closest('.sg-dot');
          if (dot) { select(selected === dot ? null : dot); return; }
          var stop = t.closest('.sg-stop');
          if (stop && selected && sameRow(stop, selected)) {
            var d = selected;
            select(null);
            place(d, stop, true);
            return;
          }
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
        
        // --- keyboard: arrows move a focused dot, Enter or Space selects it ---
        document.addEventListener('keydown', function(e) {
          var dot = e.target.closest ? e.target.closest('.sg-dot') : null;
          if (!dot) return;
          if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); select(selected === dot ? null : dot); return; }
          var pos = parseInt(dot.getAttribute('data-pos'), 10);
          var next = pos;
          if (e.key === 'ArrowRight') next = Math.min(4, pos + 1);
          else if (e.key === 'ArrowLeft') next = Math.max(0, pos - 1);
          else return;
          e.preventDefault();
          if (next === pos) return;
          var stops = dot.closest('.sg-card').querySelectorAll('.sg-stop');
          place(dot, stops[next], true);
          dot.focus();
        });
        
        // After the Scoring page is drawn, tell the server where every dot starts.
        window.DSTChipInit = function() {
          document.querySelectorAll('.sg-dot').forEach(function(d) {
            report(d, parseInt(d.getAttribute('data-pos'), 10));
          });
        };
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
                               alt = "University of Pittsburgh",
                               onerror = "this.parentElement.style.display='none'")),
                  div(class = "sidebar-title-text", "Tobacco Policy DST")
      ),
      width = 250,
      bg = "#00205B",
      fg = "#DCE6F5",
      uiOutput("toc"),
      div(class = "sidebar-reset-wrap",
          actionButton("reset_app", tagList(bs_icon("arrow-counterclockwise"), "Reset to defaults"),
                       class = "btn-reset-sidebar"))
    ),
    uiOutput("progress_ring"),
    uiOutput("main_content")
  )
)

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
  
  # Reset to defaults: confirm first, since this clears any criteria
  # selections, weights, and scores the person has changed, then reload
  # the whole session so every input goes back to its starting state.
  observeEvent(input$reset_app, {
    showModal(modalDialog(
      title = "Reset to defaults?",
      "This clears any criteria selections, weights, and scores you've changed, and starts the tool over from the beginning.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("reset_confirm", "Reset", class = "btn-primary")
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
      title = "Reset weights to defaults?",
      "This puts every weight back to its starting value. Your criteria choices and scores aren't affected.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("reset_weights_confirm", "Reset weights", class = "btn-primary")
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
    label <- if (cur == 1) "Let's start" else sprintf("Step %d of %d", cur - 1, n - 1)
    div(class = "progress-corner",
        title = sprintf("%s \u2014 %d%% of the way through", label, pct),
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
      if (is.null(v)) v <- isolate(saved[[nm]])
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
      v <- input[[paste0("switch_", cid)]]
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
      v <- input[[paste0("s_", pid, "_", cid)]]
      is.null(v) || identical(v, "")
    }, grid$policy_id, grid$criterion_id)
    grid[blank, , drop = FALSE]
  })
  
  # All navigation goes through here. Anything at or past the Ranking step
  # is blocked while scores are missing; the person is sent to Scoring
  # with a message instead.
  go_to <- function(target, via_next = FALSE) {
    target_idx <- match(target, step_ids)
    if (target_idx > furthest() + 1L || (target_idx == furthest() + 1L && !via_next)) {
      showNotification("Please work through the steps in order \u2014 use Next to continue.",
                       type = "message", duration = 4)
      return(invisible(FALSE))
    }
    if (match(target, step_ids) >= match("scoring", step_ids) && length(included_policies()) == 0) {
      current_step("policy_desc")
      showModal(modalDialog(
        title = "No policies left to compare",
        "Every policy is marked as already in place in your state, so there is nothing left to score or rank. Change at least one answer to \"No\" to continue.",
        easyClose = TRUE, footer = modalButton("OK")
      ))
      return(invisible(FALSE))
    }
    if (match(target, step_ids) >= match("results", step_ids)) {
      n_missing <- nrow(missing_scores())
      if (n_missing > 0) {
        current_step("scoring")
        showModal(modalDialog(
          title = "Some scores are still missing",
          sprintf("%d rating%s still blank. Every policy needs a rating on every selected criterion before you can see the ranking.",
                  n_missing, if (n_missing == 1) " is" else "s are"),
          easyClose = TRUE, footer = modalButton("OK")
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
      s_num <- sapply(ids, function(cid) as.numeric(input[[paste0("s_", pid, "_", cid)]]))
      names(s_num) <- ids
      cbind(policy_id = pid, compute_scores(s_num, w_raw))
    }))
  })
  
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
  
  output$weight_sliders <- renderUI({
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
      column(6, div(class = "cat-label", "Criterion")),
      column(4, div(class = "cat-label", "Weight Slider")),
      column(2, div(class = "cat-label", "Weight Value"))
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
  })
  
  output$weight_total_box <- renderUI({
    total <- weight_total()
    diff  <- 100 - total
    ok <- isTRUE(diff == 0)
    status <- if (ok) {
      "\u2014 balanced"
    } else if (diff > 0) {
      sprintf("\u2014 %d point%s left to allocate", diff, if (diff == 1) "" else "s")
    } else {
      sprintf("\u2014 %d point%s over, take some back to balance", abs(diff), if (abs(diff) == 1) "" else "s")
    }
    div(class = paste("total-box", if (ok) "ok" else "warn", "total-box-sticky"),
        sprintf("Total: %s / 100 %s", total, status))
  })
  
  output$scoring_status <- renderUI({
    n <- nrow(missing_scores())
    if (n == 0) {
      div(class = "dst-hint", bs_icon("check-circle-fill"), " All scores filled in \u2014 you're ready for the ranking.")
    } else {
      div(class = "report-summary-note", bs_icon("exclamation-diamond-fill"),
          sprintf("%d rating%s still needed before you can continue.", n, if (n == 1) "" else "s"))
    }
  })
  
  output$scoring_grid <- renderUI({
    ids <- included_criteria()
    if (length(ids) == 0) return(div(class = "dst-hint", "No criteria selected \u2014 go back and check at least one criterion."))
    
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
                  span(strong(cat_name), tags$small(sprintf("%d criteri%s", n_crit, if (n_crit == 1) "on" else "a"))),
                  span(class = "sg-tab-check", HTML("&#10003;")))
    }))
    
    panels <- lapply(seq_len(n_groups), function(gi) {
      cat_name <- names(groups)[gi]
      accent <- category_colors[[cat_name]]
      tags$section(
        class = "sg-panel", `data-group` = gi, hidden = if (gi != active_i) NA,
        div(class = "sg-panel-head",
            div(span(class = "sg-kicker", sprintf("Group %d of %d", gi, n_groups)),
                h2(cat_name), p(SG_GROUP_TEXT[[cat_name]])),
            div(class = "sg-scale-key",
                span(tags$i(class = "sg-key-dot sg-bg-unrated"), "Not rated"),
                lapply(0:3, function(sc) span(tags$i(class = sprintf("sg-key-dot sg-bg-%d", sc)),
                                              sprintf("%d \u00b7 %s", sc, SG_STOPS[sc + 2]))))),
        div(class = "sg-card-list", lapply(groups[[gi]], function(cid) {
          vals <- vapply(pols, function(pid) cell_val(cid, pid), character(1))
          sg_card(cid, pols, vals, weights[[cid]], accent)
        })),
        div(class = "sg-foot",
            if (gi > 1) tags$button(type = "button", class = "btn btn-link sg-prev", "Previous group") else div(),
            span(sprintf("Group %d of %d", gi, n_groups)),
            if (gi < n_groups) tags$button(type = "button", class = "btn btn-primary sg-next",
                                           disabled = if (!group_done[[gi]]) NA, "Next group") else div())
      )
    })
    
    div(class = "sg-root", tabs, panels,
        tags$script(HTML(sprintf(
          "window.DSTDoneCount = undefined; setTimeout(function() { if (window.DSTShowGroup) window.DSTShowGroup(%d); if (window.DSTChipInit) window.DSTChipInit(); if (window.DSTReveal) window.DSTReveal(); }, 60);",
          active_i - 1L))))
  })
  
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
  
  output$report_summary <- renderUI({
    contrib <- results()
    if (is.null(contrib)) return(NULL)
    
    totals <- aggregate(weighted_contribution ~ policy_id, contrib, sum)
    totals$policy_name <- policies$name[match(totals$policy_id, policies$id)]
    totals <- totals[order(-totals$weighted_contribution), ]
    n_policies <- nrow(totals)
    
    # Headline: name the top and bottom scorer, each with its biggest driver.
    top_pid  <- totals$policy_id[1]
    top_seg  <- contrib[contrib$policy_id == top_pid, ]
    top_seg  <- top_seg[order(-top_seg$weighted_contribution), ]
    top_seg$cname <- criteria$name[match(top_seg$criterion_id, criteria$id)]
    top_seg$eff_score <- effective_score(top_seg$raw_score, top_seg$is_reverse)
    top_drivers <- head(top_seg$cname[top_seg$eff_score >= 2], 2)
    
    headline <- sprintf("%s scored highest with %.2f out of %d points%s.",
                        totals$policy_name[1], totals$weighted_contribution[1], MAX_POSSIBLE,
                        if (length(top_drivers) > 0) sprintf(", driven mainly by %s", paste(top_drivers, collapse = " and ")) else "")
    
    if (n_policies > 1) {
      low_pid <- totals$policy_id[n_policies]
      low_seg <- contrib[contrib$policy_id == low_pid, ]
      low_seg <- low_seg[order(low_seg$weighted_contribution), ]
      low_seg$cname <- criteria$name[match(low_seg$criterion_id, criteria$id)]
      low_seg$eff_score <- effective_score(low_seg$raw_score, low_seg$is_reverse)
      low_drags <- head(low_seg$cname[low_seg$eff_score == 1], 2)
      
      headline <- paste0(headline, sprintf(" %s scored lowest with %.2f out of %d points%s.",
                                           totals$policy_name[n_policies], totals$weighted_contribution[n_policies], MAX_POSSIBLE,
                                           if (length(low_drags) > 0) sprintf(", held back by %s", paste(low_drags, collapse = " and ")) else ""))
    }
    
    # Flag it when the top score(s) are close enough that "highest" shouldn't
    # be read as a clear-cut winner -- 0.15 points (5% of the 3-point maximum) is a judgment call,
    # adjust here if your team wants a tighter or looser bar.
    closeness_note <- NULL
    if (n_policies > 1) {
      best <- totals$weighted_contribution[1]
      gap <- best - totals$weighted_contribution[2]
      if (gap <= 0.15) {
        tied_names <- totals$policy_name[totals$weighted_contribution >= best - 0.15]
        closeness_note <- if (round(gap, 2) == 0) {
          sprintf("%s are essentially tied \u2014 treat this as a close call, not a clear winner.",
                  paste(tied_names, collapse = " and "))
        } else {
          sprintf("%s are within %.2f points of each other \u2014 treat this as a close call, not a clear winner.",
                  paste(tied_names, collapse = " and "), gap)
        }
      }
    }
    
    # Transparency: say plainly how many of the 11 possible criteria this
    # particular comparison actually used, since a reader with no other
    # context has no way to know the team dropped some.
    ids <- included_criteria()
    excluded_names <- criteria$name[!(criteria$id %in% ids)]
    inclusion_note <- if (length(excluded_names) == 0) {
      sprintf("This comparison used all %d available criteria.", nrow(criteria))
    } else {
      sprintf("This comparison used %d of %d available criteria; %s %s not included.",
              length(ids), nrow(criteria), paste(excluded_names, collapse = ", "),
              if (length(excluded_names) == 1) "was" else "were")
    }
    
    # Same idea for policies: say which ones were left out because the state
    # already has them.
    left_out <- policies$name[!(policies$id %in% included_policies())]
    policy_note <- if (length(left_out) > 0) {
      sprintf("Not compared because your state already has %s: %s.",
              if (length(left_out) == 1) "it" else "them", paste(left_out, collapse = ", "))
    }
    
    div(class = "report-summary",
        div(class = "report-summary-title", "At a glance"),
        p(class = "report-summary-headline", headline),
        if (!is.null(closeness_note))
          div(class = "report-summary-note", bs_icon("exclamation-diamond-fill"), closeness_note),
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
          sprintf("%s \u2014 rated %s (lower is the better outcome here)", seg$cname[j], seg$label[j])
        } else {
          sprintf("%s \u2014 rated %s", seg$cname[j], seg$label[j])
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
        list(tags$li(class = "driver-empty", "Nothing rated Medium or High yet."))
      drag_items <- if (length(drag_idx) > 0) lapply(drag_idx, function(j) tags$li(describe_item(j))) else
        list(tags$li(class = "driver-empty", "Nothing rated Low \u2014 no clear weak spots."))
      neutral_items <- if (length(neutral_idx) > 0) lapply(neutral_idx, function(j) tags$li(describe_item(j))) else NULL
      
      lead <- sprintf("%s ranked #%d of %d%s.",
                      pname, rank, n_policies, if (tied) " (tied)" else "")
      
      table_rows <- lapply(seq_len(nrow(seg)), function(j) {
        cid <- seg$criterion_id[j]
        tags$tr(
          tags$td(class = "pr-td-crit",
                  span(class = "legend-dot", style = sprintf("background:%s;", crit_colors[[cid]])),
                  seg$cname[j]),
          tags$td(class = "pr-td-rating", seg$label[j]),
          tags$td(class = "pr-td-weight", sprintf("%.0f pts", seg$weight_pct[j])),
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
                  div(class = "driver-box-title", bs_icon("arrow-up-circle-fill"), "What boosted this score"),
                  tags$ul(class = "driver-list", boost_items)),
              div(class = "driver-box drag",
                  div(class = "driver-box-title", bs_icon("arrow-down-circle-fill"), "What pulled it down"),
                  tags$ul(class = "driver-list", drag_items)),
              if (!is.null(neutral_items))
                div(class = "driver-box neutral",
                    div(class = "driver-box-title", bs_icon("dash-circle-fill"), "Not currently a factor"),
                    tags$ul(class = "driver-list", neutral_items))
          ),
          tags$details(class = "policy-report-details",
                       tags$summary("Show criterion-by-criterion breakdown"),
                       tags$table(class = "policy-report-table",
                                  tags$thead(tags$tr(
                                    tags$th("Criterion"), tags$th("Rating"), tags$th("Weight (of 100)"), tags$th("Contribution")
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
      return(div(class = "dst-hint", "Set your criteria, weights, and scores first to see a ranking."))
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
                  sprintf("%.2f out of a possible %d points", total, MAX_POSSIBLE)),
              div(id = cap_id, class = "rank-seg-caption")
          )
      )
    })
    
    axis <- div(class = "rank-axis",
                div(class = "spacer"),
                div(class = "rank-axis-labels",
                    span("0"), span("1"), span("2"), span("3 (highest possible score)"))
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
  
  output$main_content <- renderUI({
    step <- current_step()
    # Policies still being compared (isolated: this only changes on the Policy
    # descriptions page, and the page re-draws whenever you navigate).
    pol_in <- policies[policies$id %in% isolate(included_policies()), , drop = FALSE]
    
    body <- switch(step,
                   intro = tagList(
                     page_heading("compass", "Introduction"),
                     p(class = "dst-hint", "A step-by-step tool for comparing ENDS and youth-access tobacco policies against the criteria that matter most in your state."),
                     div(class = "intro-lead",
                         p("Every state weighing its next move on e-cigarette and youth-access policy faces the same problem: several plausible options, and no single \u201cright\u201d answer. This tool doesn't decide for you \u2014 it gives your team a shared, transparent way to compare four policy options side by side."),
                         p("You'll choose which decision criteria matter to your state, weigh those criteria by importance, score each policy against them, and end up with a ranked comparison you can bring into your next planning conversation.")
                     ),
                     div(class = "intro-checklist",
                         div(class = "intro-checklist-title", "What you'll do next"),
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
                   example = tagList(
                     page_heading("signpost-split", "Example use case"),
                     p(class = "dst-hint", "A quick walkthrough of how a state team might use this tool."),
                     div(class = "example-step",
                         span(class = "enum", "1"),
                         div(strong("Start from a real decision."), " A state health department is weighing four possible next steps for its tobacco control program and needs to bring a recommendation to leadership.")),
                     div(class = "example-step",
                         span(class = "enum", "2"),
                         div(strong("Narrow the criteria."), " The team reviews the 11 decision criteria and drops any that don't apply to their state's current context.")),
                     div(class = "example-step",
                         span(class = "enum", "3"),
                         div(strong("Set priorities."), " They adjust the weight sliders to reflect what matters most locally \u2014 for example, giving more weight to legislative support if a bill is already in motion.")),
                     div(class = "example-step",
                         span(class = "enum", "4"),
                         div(strong("Score each policy."), " Using local data, published evidence, and staff judgment, the team rates each policy None/Low/Medium/High on every criterion.")),
                     div(class = "example-step",
                         span(class = "enum", "5"),
                         div(strong("Review the ranking."), " The results page shows which policy scores highest overall, and which criteria are driving that score \u2014 giving the team a defensible starting point for their recommendation."))
                   ),
                   policy_desc = tagList(
                     page_heading("clipboard-data", "Policy descriptions"),
                     p(class = "dst-hint", "The four policy options this tool compares. If your state already has a policy, answer Yes and it will be left out of the comparison."),
                     lapply(seq_len(nrow(policies)), function(i) {
                       pid <- policies$id[i]
                       has_it <- identical(isolate(have_policy[[pid]]), "Yes")
                       div(id = paste0("policy_card_", pid),
                           class = paste("policy-card", if (has_it) "policy-removed"),
                           div(class = "pname", glossify(policies$name[i])),
                           div(class = "pdesc", glossify(policies$description[i])),
                           div(class = "policy-have",
                               span(class = "policy-have-q", "Does your state already have this policy?"),
                               radioButtons(paste0("has_", pid), NULL, choices = c("Yes", "No"),
                                            selected = if (has_it) "Yes" else "No", inline = TRUE)),
                           div(class = "policy-removed-note", style = if (!has_it) "display:none;",
                               "Left out of the comparison \u2014 your state already has this policy."))
                     })
                   ),
                   criteria = tagList(
                     page_heading("check2-square", "Which criteria matter to your state?"),
                     p(class = "dst-hint", "All 11 criteria, grouped by category. Toggle off anything not relevant to your state \u2014 it's dropped from weighting and scoring."),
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
                                   div(class = "criterion-toggle-desc", sub$description[i])),
                               tags$label(class = "switch-wrap",
                                          tags$input(type = "checkbox", id = paste0("switch_", cid),
                                                     checked = if (is.null(on_now) || isTRUE(on_now)) "checked"),
                                          tags$span(class = "switch-slider"))
                           )
                         })
                       )
                     })
                   ),
                   weights = tagList(
                     page_heading("sliders", "Allocate 100 points across your criteria"),
                     p(class = "dst-hint", "Points started from a survey of peers in state tobacco control \u2014 adjust freely. Unchecking a criterion on the previous page spreads its points evenly across the rest."),
                     div(class = "weights-actions",
                         actionButton("reset_weights", tagList(bs_icon("arrow-counterclockwise"), "Reset weights to defaults"),
                                      class = "btn-outline-secondary btn-sm")),
                     uiOutput("weight_total_box"),
                     uiOutput("weight_sliders")
                   ),
                   scoring = tagList(
                     page_heading("star-half", "Score each policy on each criterion"),
                     p(class = "dst-hint", "None = 0, Low = 1, Medium = 2, High = 3. The tool converts these to numbers for the weighted sum. Any scores your team has already provided are pre-filled below; anything left blank (highlighted below) needs a rating chosen before the results will be complete."),
                     div(class = "evidence-reference",
                         div(class = "evidence-reference-title", "Evidence \u2014 pick a policy to reference while you score it"),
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
                     uiOutput("scoring_grid")
                   ),
                   results = tagList(div(id = "print-source-results",
                                         page_heading("bar-chart-line", "Policy comparison report"),
                                         p(class = "dst-hint", "Generated ", format(Sys.Date(), "%B %d, %Y"),
                                           " \u2014 a self-contained summary of how each policy scored, meant to stand on its own in a meeting or printout."),
                                         results_buttons(),
                                         uiOutput("report_summary"),
                                         div(class = "report-intro",
                                             div(class = "report-intro-title", "How to read this report"),
                                             p("Each policy below was scored using the criteria your team chose, weighted by how important your team said they were, and rated None/Low/Medium/High using local data, published evidence, and staff judgment."),
                                             p(sprintf("Each policy's total score is out of a possible %d points \u2014 %d would mean every criterion was rated as favorably as possible.", MAX_POSSIBLE, MAX_POSSIBLE)),
                                             p("Three criteria run in reverse: for ", strong("industry pushback"), ", ", strong("preemption"), ", and ", strong("net budgetary impact"), ", a lower rating is the better outcome, so a policy rated \u201cNone\u201d on these adds the most to its score, and \u201cHigh\u201d adds the least."),
                                             p("For each policy, the green box lists what's helping its case and the red box lists what's genuinely holding it back. A gray box appears too if anything is rated in a way that contributes nothing either way \u2014 the table underneath has the full, criterion-by-criterion math.")
                                         ),
                                         uiOutput("policy_reports"),
                                         div(class = "results-chart-section",
                                             page_heading("bar-chart-line", "How the policies stack up"),
                                             p(class = "dst-hint", sprintf("Each bar shows a policy's total score out of a possible %d points \u2014 %d would mean every criterion you selected was rated as favorably as possible. Segment colors show which criteria are driving that score; hover or tap a segment for its exact contribution.", MAX_POSSIBLE, MAX_POSSIBLE)),
                                             uiOutput("results_board")
                                         )
                   ),
                   div(id = "print-source-onepage", class = "print-source-hidden", uiOutput("onepage_summary"))
                   ),
                   next_steps = tagList(
                     page_heading("flag", "What to do now"),
                     p(class = "dst-hint", "A few prompts to bring into your next team discussion."),
                     p("Treat this ranking as a starting point, not a final answer:"),
                     tagList(lapply(
                       c("Which policy or policies should we prioritize, and does the ranking match our gut sense? If not, why not?",
                         "Where are we missing data or evidence \u2014 which scores were guesses versus grounded in something solid?",
                         "Are there criteria we should add, drop, or reweight before taking this further?",
                         "Who else needs to weigh in before we move from analysis to a recommendation?",
                         "What would it take to pilot or test the top-ranked policy before committing more broadly?"),
                       function(txt) {
                         div(class = "discuss-item",
                             span(class = "discuss-icon-wrap", bs_icon("chat-left-text")),
                             div(txt))
                       }
                     ))
                   )
    )
    
    idx <- match(step, step_ids)
    nav_row <- div(class = "footer-nav",
                   if (idx > 1) actionButton("nav_back", tagList(bs_icon("chevron-left"), "Back"), class = "btn-outline-secondary") else div(),
                   # Ranking page only: a second Preview & print button between
                   # Back and Next, so it's at the bottom of the report too.
                   if (step == "results") results_buttons(),
                   if (idx < length(step_ids)) {
                     if (step == "example") {
                       # Friendly, eye-catching start button (styled by .btn-start)
                       actionButton("nav_next", tagList("Let's get started", bs_icon("arrow-right-circle-fill")), class = "btn-primary btn-start")
                     } else {
                       actionButton("nav_next", tagList("Next", bs_icon("chevron-right")), class = "btn-primary")
                     }
                   } else div()
    )
    
    div(class = "dst-card", body, nav_row)
  })
}

shinyApp(ui, server)