# ============================================================================
#  content.R  -  ALL the wording in the Tobacco Policy DST
# ============================================================================
#  This file is read by app.R when the app starts. Change words HERE; you should
#  not need to open app.R for language changes.
#
#  RULES FOR EDITING
#   * Keep every piece of text inside its "double quotes". To show a quote mark
#     inside text, write \"  (for example:  "Change the answer to \"No\"" ).
#   * Placeholders such as %s, %d and %.2f are filled in by the app (a name, a
#     count, a score). Keep them, and keep them in the SAME ORDER.
#   * {group}, {left} and {n} are filled in by the browser. Keep them too.
#   * Where a note says "a little HTML is allowed", you may use <strong>bold</strong>.
#   * Do not change ids (the quoted names like "flavor", "evidence", "scoring").
#     They tie the pieces of the app together; only change the visible text.
#   * Save the file as UTF-8 (the default in RStudio) so dashes and curly quotes show.
#   * After editing, run the app again. If it fails to start, an unbalanced quote or a
#     missing comma is the usual cause - the error message names the line.
#
#  CONTENTS
#   1. Group names            CAT, OP_CATEGORY_LABEL, SG_GROUP_TEXT
#   2. Policies               policies
#   3. Criteria               criteria, OP_SHORT
#   4. Rating labels          score_choices
#   5. Pages and pop-ups      step_labels, intro_timeline, TRANSITION_MSG
#      5b. Scoring labels     SG_STOPS, SG_POLICY (names on the draggable dots)
#   6. Glossary               GLOSSARY
#   7. Everything else        TXT  (grouped by page)
# ============================================================================

# ---- 1. GROUP NAMES ---------------------------------------------------------
# The three groups the criteria are sorted into. The names appear on the Criteria,
# Weights and Scoring pages. Rename them here and every page follows.
# (Keep the names on the left - data / process / support - unchanged.)
CAT <- c(data    = "Data and evidence",
         process = "Logistical/process",
         support = "Expected policy support")

# Shorter versions used in the one-page summary legend.
OP_CATEGORY_LABEL <- setNames(c("Data & evidence", "Logistical & process", "Expected policy support"), CAT)

# One-line description shown under each group heading on the Scoring page.
SG_GROUP_TEXT <- setNames(c(
  "Strength, relevance, and applicability of the evidence",
  "Practical and political feasibility of implementation",
  "Likely support from decision-makers, partners, and the public"
), CAT)

# ---- 2. POLICIES -------------------------------------------------------------
# name = shown everywhere; description = Policy descriptions page and the report;
# evidence = notes shown on the Scoring page (use "\n" for a paragraph break).
# Keep the ids ("flavor", "tax", "registry", "t21") and the order.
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

# ---- 3. CRITERIA -------------------------------------------------------------
# name / description = Criteria, Weights and Scoring pages.
# default_weight = the starting points (all eleven add up to 100).
# Keep the ids and the order (the three "reversed" criteria are set in app.R).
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
  category = c(rep(CAT[["data"]], 4), rep(CAT[["process"]], 3), rep(CAT[["support"]], 4)),
  default_weight = c(12, 3, 18, 18, 1, 7, 4, 7, 8, 13, 9),
  stringsAsFactors = FALSE
)

# Short names used in the one-page summary ("Strongest on" / "Weakest on").
OP_SHORT <- c(
  data_gap = "State data show a gap", other_states = "Other states have enacted it",
  evidence = "Evidence it works", priority_pop = "Serves priority populations",
  industry_pushback = "Industry pushback", preemption = "Local action preempted",
  budget = "Net budgetary impact", public_support = "Public support",
  branch_support = "Our branch's support", legislature_support = "Legislature's support",
  partners_aligned = "Partners aligned"
)

# ---- 4. RATING LABELS ----------------------------------------------------------
# Rating scale: None/Low/Medium/High -> 0/1/2/3. This is the only place
# that mapping is defined; everything else (dropdowns, labels, the backend
# scores-file parser) reads from this same vector.
score_choices <- c("None" = "0", "Low" = "1", "Medium" = "2", "High" = "3")

# ---- 5. PAGES AND POP-UPS -------------------------------------------------------
# Names of the eight steps in the sidebar, in order.
step_labels <- c("Introduction", "Example use case", "Policy descriptions", "Criteria", "Weights", "Scoring", "Ranking", "What to do now")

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

# The pop-up shown the first time someone moves on from the Criteria, Weights or
# Scoring page. Keyed by the step they are moving TO.
TRANSITION_MSG <- c(
  weights = "Nice job! Next up: deciding how much each criterion matters.",
  scoring = "Great! Only scoring left to go!",
  results = "Well done! Now we can see how the policies compare!"
)

# ---- 5b. SCORING-PAGE LABELS -------------------------------------------------
# The five places a policy dot can sit, left to right (the first is "not yet rated").
SG_STOPS <- c("Not rated", "None", "Low", "Medium", "High")

# The short name printed on each draggable dot (compact) and its two-letter form (short).
# Keep the ids and the order. (The color column is no longer used.)
SG_POLICY <- data.frame(
  id      = c("flavor", "tax", "registry", "t21"),
  compact = c("Flavor ban", "10% tax", "Registry", "T21"),
  short   = c("FB", "ET", "ER", "T21"),
  color   = c("#2865d8", "#8a4fc7", "#16837a", "#c96a27"),
  stringsAsFactors = FALSE
)

# ---- 6. GLOSSARY -----------------------------------------------------------------
# The first time one of these abbreviations appears in a policy description, it gets
# a dotted underline and this explanation on hover.
GLOSSARY <- list(
  "ENDS" = "Electronic Nicotine Delivery Systems — vapes, e-cigarettes, and similar devices.",
  "T21"  = "Tobacco 21 — the law setting the minimum legal sales age for tobacco products at 21."
)

# ---- 7. EVERYTHING ELSE: TXT ---------------------------------------------------
# Grouped by page. Each line is   name = "text",   followed by a note on where it shows.
# Do not rename the names on the left (app.R looks them up).
TXT <- list(

  # ------------------------------------------------------------------
  #  APP-WIDE
  # ------------------------------------------------------------------
  app_title = "Tobacco Policy DST",   # sidebar title and the header of the one-page summary
  logo_alt = "University of Pittsburgh",   # description of the logo for screen readers
  sidebar_reset = "Reset to defaults",   # sidebar button

  # ------------------------------------------------------------------
  #  NAVIGATION BUTTONS, POP-UP WINDOWS AND MESSAGES
  # ------------------------------------------------------------------
  nav_back = "Back",
  nav_next = "Next",
  nav_start = "Let's get started",   # replaces "Next" on the Example use case page
  btn_cancel = "Cancel",
  btn_ok = "OK",
  btn_reset = "Reset",
  modal_reset_title = "Reset to defaults?",
  modal_reset_body = "This clears any criteria selections, weights, and scores you've changed, and starts the tool over from the beginning.",
  modal_reset_weights_title = "Reset weights to defaults?",
  modal_reset_weights_body = "This puts every weight back to its starting value. Your criteria choices and scores aren't affected.",
  btn_reset_weights = "Reset weights",   # confirm button in the weights reset window
  progress_start = "Let's start",   # caption under the progress wheel on the Introduction page
  progress_step = "Step %d of %d",   # caption under the progress wheel; the two numbers are the current step and the total
  progress_tooltip = "%s — %d%% of the way through",   # hover text on the progress wheel
  skip_notice = "Please work through the steps in order — use Next to continue.",   # small notice if someone clicks a step they have not reached
  no_policies_title = "No policies left to compare",
  no_policies_body = "Every policy is marked as already in place in your state, so there is nothing left to score or rank. Change at least one answer to \"No\" to continue.",
  missing_modal_title = "Some scores are still missing",
  missing_modal_one = "1 rating is still blank. Every policy needs a rating on every selected criterion before you can see the ranking.",
  missing_modal_many = "%d ratings are still blank. Every policy needs a rating on every selected criterion before you can see the ranking.",

  # ------------------------------------------------------------------
  #  PAGE 1 - INTRODUCTION
  # ------------------------------------------------------------------
  intro_heading = "Introduction",
  intro_subtitle = "A step-by-step tool for comparing ENDS and youth-access tobacco policies against the criteria that matter most in your state.",
  intro_p1 = "Every state weighing its next move on e-cigarette and youth-access policy faces the same problem: several plausible options, and no single “right” answer. This tool doesn't decide for you — it gives your team a shared, transparent way to compare four policy options side by side.",
  intro_p2 = "You'll choose which decision criteria matter to your state, weigh those criteria by importance, score each policy against them, and end up with a ranked comparison you can bring into your next planning conversation.",
  intro_next_title = "What you'll do next",   # the numbered list itself is intro_timeline at the top of this file

  # ------------------------------------------------------------------
  #  PAGE 2 - EXAMPLE USE CASE
  # ------------------------------------------------------------------
  example_heading = "Example use case",
  example_subtitle = "A quick walkthrough of how a state team might use this tool.",
  example_1_title = "Start from a real decision.",   # bold lead-in
  example_1_text = "A state health department is weighing four possible next steps for its tobacco control program and needs to bring a recommendation to leadership.",
  example_2_title = "Narrow the criteria.",   # bold lead-in
  example_2_text = "The team reviews the 11 decision criteria and drops any that don't apply to their state's current context.",
  example_3_title = "Set priorities.",   # bold lead-in
  example_3_text = "They adjust the weight sliders to reflect what matters most locally — for example, giving more weight to legislative support if a bill is already in motion.",
  example_4_title = "Score each policy.",   # bold lead-in
  example_4_text = "Using local data, published evidence, and staff judgment, the team rates each policy None/Low/Medium/High on every criterion.",
  example_5_title = "Review the ranking.",   # bold lead-in
  example_5_text = "The results page shows which policy scores highest overall, and which criteria are driving that score — giving the team a defensible starting point for their recommendation.",

  # ------------------------------------------------------------------
  #  PAGE 3 - POLICY DESCRIPTIONS
  # ------------------------------------------------------------------
  policy_heading = "Policy descriptions",
  policy_subtitle = "The four policy options this tool compares. If your state already has a policy, answer Yes and it will be left out of the comparison.",
  policy_have_question = "Does your state already have this policy?",   # the answer choices stay Yes / No
  policy_left_out_note = "Left out of the comparison — your state already has this policy.",

  # ------------------------------------------------------------------
  #  PAGE 4 - CRITERIA
  # ------------------------------------------------------------------
  criteria_heading = "Which criteria matter to your state?",
  criteria_subtitle = "All 11 criteria, grouped by category. Toggle off anything not relevant to your state — it's dropped from weighting and scoring.",

  # ------------------------------------------------------------------
  #  PAGE 5 - WEIGHTS
  # ------------------------------------------------------------------
  weights_heading = "Allocate 100 points across your criteria",
  weights_subtitle = "Points started from a survey of peers in state tobacco control — adjust freely. Unchecking a criterion on the previous page spreads its points evenly across the rest.",
  weights_reset_button = "Reset weights to defaults",
  weights_col_slider = "Weight Slider",
  weights_col_value = "Weight Value",
  weights_total_line = "Total: %s / 100 %s",   # the second %s is one of the status messages below
  weights_col_criterion = "Criterion",
  weights_balanced = "— balanced",
  weights_left_one = "— 1 point left to allocate",
  weights_left_many = "— %d points left to allocate",
  weights_over_one = "— 1 point over, take some back to balance",
  weights_over_many = "— %d points over, take some back to balance",

  # ------------------------------------------------------------------
  #  PAGE 6 - SCORING
  # ------------------------------------------------------------------
  scoring_heading = "Score each policy on each criterion",
  scoring_subtitle = "None = 0, Low = 1, Medium = 2, High = 3. The tool converts these to numbers for the weighted sum. Any scores your team has already provided are pre-filled below; anything left blank (highlighted below) needs a rating chosen before the results will be complete.",
  scoring_evidence_title = "Evidence — pick a policy to reference while you score it",
  scoring_all_filled = "All scores filled in — you're ready for the ranking.",
  scoring_no_criteria = "No criteria selected — go back and check at least one criterion.",
  group_of = "Group %d of %d",   # small heading and footer text on each group
  dots_instruction = "Drag a policy, or select it and choose a score",   # small line on each criterion card
  scale_key_item = "%d · %s",   # legend at the top right of each group: number, then rating name
  card_aria = "Scores for %s",   # read aloud by screen readers
  group_prev = "Previous group",
  group_next = "Next group",
  card_weight_badge = "Weight %s",   # badge on each criterion card
  scoring_missing_one = "1 rating is still needed before you can continue.",
  scoring_missing_many = "%d ratings are still needed before you can continue.",
  dot_choose = "Choose a score for {name}",   # shown on a card after a policy dot is selected; keep {name}
  dot_aria = "{name}: {label}. Use the left and right arrow keys to change the score.",   # read aloud by screen readers; keep {name} and {label}
  criteria_count_one = "1 criterion",   # under each group tab
  criteria_count_many = "%d criteria",   # under each group tab

  # ------------------------------------------------------------------
  #  PAGE 7 - RANKING (REPORT AND CHARTS)
  # ------------------------------------------------------------------
  report_heading = "Policy comparison report",
  report_generated = "Generated",   # followed by the date
  report_generated_rest = "— a self-contained summary of how each policy scored, meant to stand on its own in a meeting or printout.",
  report_howto_title = "How to read this report",
  report_howto_1 = "Each policy below was scored using the criteria your team chose, weighted by how important your team said they were, and rated None/Low/Medium/High using local data, published evidence, and staff judgment.",
  report_howto_2 = "Each policy's total score is out of a possible %d points — %d would mean every criterion was rated as favorably as possible.",   # the two %d are the maximum score
  report_howto_4 = "For each policy, the green box lists what's helping its case and the red box lists what's genuinely holding it back. A gray box appears too if anything is rated in a way that contributes nothing either way — the table underneath has the full, criterion-by-criterion math.",
  report_chart_heading = "How the policies stack up",
  report_chart_hint = "Each bar shows a policy's total score out of a possible %d points — %d would mean every criterion you selected was rated as favorably as possible. Segment colors show which criteria are driving that score; hover or tap a segment for its exact contribution.",   # the two %d are the maximum score
  results_empty = "Set your criteria, weights, and scores first to see a ranking.",
  results_bar_sub = "%.2f out of a possible %d points",
  results_axis_max = "3 (highest possible score)",
  at_a_glance = "At a glance",   # box title on the report and eyebrow on the one-page summary
  report_top = "%s scored highest with %.2f out of %d points%s.",   # %s name, %.2f score, %d maximum, %s = the "driven mainly by" phrase
  report_top_drivers = ", driven mainly by %s",
  report_low = "%s scored lowest with %.2f out of %d points%s.",
  report_low_drags = ", held back by %s",
  join_and = " and ",   # joins names in a list; keep the spaces
  report_tied = "%s are essentially tied — treat this as a close call, not a clear winner.",
  report_close = "%s are within %.2f points of each other — treat this as a close call, not a clear winner.",
  report_used_all = "This comparison used all %d available criteria.",
  report_used_some = "This comparison used %d of %d available criteria; %s %s not included.",
  was = "was",   # "... was not included"
  were = "were",   # "... were not included"
  left_out_note = "Not compared because your state already has %s: %s.",   # %s = it/them, then the policy names
  left_out_it = "it",
  left_out_them = "them",
  card_nothing_boost = "Nothing rated Medium or High yet.",
  card_nothing_drag = "Nothing rated Low — no clear weak spots.",
  card_item_reverse = "%s — rated %s (lower is the better outcome here)",
  card_item = "%s — rated %s",
  card_lead = "%s ranked #%d of %d%s.",   # the last %s is the "(tied)" note
  card_tied = "(tied)",
  card_boost_title = "What boosted this score",
  card_drag_title = "What pulled it down",
  card_neutral_title = "Not currently a factor",
  card_breakdown = "Show criterion-by-criterion breakdown",
  table_col_criterion = "Criterion",
  table_col_rating = "Rating",
  table_col_weight = "Weight (of 100)",
  table_col_contribution = "Contribution",
  table_pts = "%.0f pts",
  btn_preview_print = "Preview & print",
  btn_one_page = "One-page summary",
  report_howto_reverse = "Three criteria run in reverse: for <strong>industry pushback</strong>, <strong>preemption</strong>, and <strong>net budgetary impact</strong>, a lower rating is the better outcome, so a policy rated “None” on these adds the most to its score, and “High” adds the least.",   # a little HTML is allowed here: <strong>bold</strong>

  # ------------------------------------------------------------------
  #  PAGE 8 - WHAT TO DO NOW
  # ------------------------------------------------------------------
  next_heading = "What to do now",
  next_subtitle = "A few prompts to bring into your next team discussion.",
  next_lead = "Treat this ranking as a starting point, not a final answer:",
  next_steps_prompts = c(
    "Which policy or policies should we prioritize, and does the ranking match our gut sense? If not, why not?",
    "Where are we missing data or evidence — which scores were guesses versus grounded in something solid?",
    "Are there criteria we should add, drop, or reweight before taking this further?",
    "Who else needs to weigh in before we move from analysis to a recommendation?",
    "What would it take to pilot or test the top-ranked policy before committing more broadly?"
  ),   # the discussion prompts, one per line

  # ------------------------------------------------------------------
  #  ONE-PAGE SUMMARY (PRINTABLE SHEET)
  # ------------------------------------------------------------------
  op_only_policy = "%s is the only policy being compared.",
  op_tied = "%s are tied for first.",
  op_ahead_close = "%s comes out ahead, but it’s a close call.",
  op_ahead = "%s comes out ahead.",
  op_scored_one = "It scored %.2f out of 3 points.",
  op_scored_tie = "They each scored %.2f out of 3 points.",
  op_trails = "%s trails at %.2f.",
  op_follows_while = "%s, while %s trails at %.2f.",
  op_follows = "%s follows at %.2f",
  op_nothing_stands_out = "Nothing stands out",
  op_no_weak_spots = "No clear weak spots",
  op_based_all = "Based on %d criteria and team-set weights.",
  op_based_some = "Based on %d of %d criteria and team-set weights.",
  op_sheet_label = "Decision Analysis",   # small label in the top-right corner, above the date
  op_compare_title = "How the policies compare",
  op_weighted_results = "Weighted results",
  op_max_score = "Maximum score · %.2f",
  op_signals_eyebrow = "Policy signals",
  op_signals_title = "What stands out for each option",
  op_signals_sub = "Highest and lowest contributing criteria",
  op_col_policy = "Policy",
  op_col_strongest = "Strongest on",
  op_col_weakest = "Weakest on",
  op_meeting_eyebrow = "For the meeting",
  op_questions_title = "Questions to discuss",
  op_question_1 = "Do these rankings match your gut sense? If not, why not?",
  op_question_2 = "Which ratings were estimates rather than grounded in evidence?",
  op_question_3 = "Who else should weigh in before this becomes a recommendation?",
  op_calc_title = "How scores were calculated.",
  op_calc_text = "Ratings run from None to High, producing a score out of 3 points. Lower ratings are better for industry pushback, local preemption, and net budgetary impact.",
  op_footer_tag = "Policy comparison · 01",   # small tag at the bottom-right of the sheet
  op_behind_close = "%s is just <strong>%.2f points behind</strong>.",   # a little HTML is allowed here; %s = policy name, %.2f = the gap
  op_behind = "%s is <strong>%.2f points behind</strong>.",   # a little HTML is allowed here

  # ------------------------------------------------------------------
  #  POP-UPS AND PRINT WINDOW (SHOWN BY THE BROWSER)
  # ------------------------------------------------------------------
  print_preview_title = "Print preview",
  print_button = "Print / save as PDF",
  print_close = "Close",
  cheer_all_groups_done = "All groups rated. Great work, you are ready for the ranking!",   # pop-up after the last Scoring group is finished
  cheer_group_done = "Nice work! {group} is done. {left}.",   # pop-up after a Scoring group; keep {group} and {left}
  cheer_groups_left_one = "1 group to go",
  cheer_groups_left_many = "{n} groups to go"   # keep {n}
)
