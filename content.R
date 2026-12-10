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
    "A flavor ban would stop the sale of any tobacco product with flavors, including menthol. Any tobacco product includes vaping/ENDS, cigarettes, and all other tobacco products.",
    
    "A tax on ENDS products would increase the price of ENDS products using a tax. The specifics of the tax approach are left up to the state (e.g., sales or excise tax), but we assume that the end result of the tax would be to raise the cost of ENDS products by about 10%. Depending on your context, this policy option could either focus on (1) creating a new tax, or (2) increasing an existing tax rate.",
    
    "An ENDS registry would require tobacco retailers to only sell ENDS products that are FDA approved and exist in the registry.",
    
    "Tobacco 21 (T21) is a federal law that prevents the sale of tobacco to anyone under the age of 21, and most states also have their own, additional T21 policy.
    Depending on your context, this policy option could either focus on (1) enacting a state-level T21 or (2) increasing Tobacco 21 enforcement that would increase the number of random inspections conducted to fine tobacco retailers who sell to underage buyers."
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
    "The extent to which localities are prohibited from enacting stricter tobacco control policies than the state.",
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
step_labels <- c("Introduction", "Example use case", "Policy descriptions", "Criteria", "Weights", "Scoring", "Ranking", "What to do now", "References and contact")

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
  results = "Well done! Now we can see how the policies compare."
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
  intro_subtitle = "This tool will help you compare different policies that impact ENDS access in your state.",
  
  intro_p1 = "Your tobacco control program may be facing a common issue: there are many potential policy options that could help address ENDS use - particularly by youth - in your state, but navigating evidence and tradeoffs between policies can be complicated.", 
  intro_p2 = "The purpose of this tool is to help you and your state tobacco control program understand how different policy options compare. The goal is to help you weigh what matters to you, alongside evidence and policy expectations, so that your team can have more transparent, shared discussions.", 
  intro_p3 = "After working through the tool, you'll end up with a ranked comparison of up to 4 policies that can help shape your planning and prioritization discussions.",
  intro_p4 = "In the tool, you'll work through sequential pages where you choose what criteria matter to your state, how important those criteria are, score policies using evidence and your own expertise.", 
  intro_p5 = "You are able to save your work, so you don't need to compete this all in one go.",
  
  intro_next_title = "What you'll do next",   # the numbered list itself is intro_timeline at the top of this file
  
  # ------------------------------------------------------------------
  #  PAGE 2 - EXAMPLE USE CASE
  # ------------------------------------------------------------------
  example_heading = "Example use case",
  example_subtitle = "Here's a quick walkthrough of how you could use this tool.",
  
  example_1_title = "Strategic planning.",   # bold lead-in
  example_1_text = "A department is undertaking regular strategic planning and wants to consider prioritizing a policy that impact ENDS use in their state, but isn't sure how to decide between options like a flavor ban, tax, or stronger Tobacco 21 implementation.",
  
  example_2_title = "Consider what matters.",   # bold lead-in
  example_2_text = "Their team reviews the criteria included in the tool, and selects those that seem relevant to their state context.",
  
  example_3_title = "Set priorities.",   # bold lead-in
  example_3_text = "For each of the criteria they included, they discuss and decide the relative importance of each — for example, giving more weight to legislative support if a bill is already in motion.",
  
  example_4_title = "Score each policy.",   # bold lead-in
  example_4_text = "Using local data, published evidence, and staff judgment, the team rates each policy their selected criteria.",
  
  example_5_title = "Review results.",   # bold lead-in
  example_5_text = "The team reviews the results of the exercise, which shows which policy option(s) are most aligned with their priorities and also scored the highest. This helps give them a transparent starting point for their strategic planning process.",
  
  example_6_title = "Iterate as needed.",   # bold lead-in
  example_6_text = "After discussion, the team decides that they didn't give a high enough priority to 'public support for the policy'. They return to the tool, modify their priorities, and see how that changes their results.",
  
  # ------------------------------------------------------------------
  #  PAGE 3 - POLICY DESCRIPTIONS
  # ------------------------------------------------------------------
  policy_heading = "Policy descriptions",
  policy_subtitle = "These are the policy options the tool is able to compare. If your state already has a policy, answer Yes and it will be left out of the comparison.",
  policy_have_question = "Does your state already have this policy?",   # the answer choices stay Yes / No
  policy_left_out_note = "Left out of the comparison — your state already has this policy.",
  
  # ------------------------------------------------------------------
  #  PAGE 4 - CRITERIA
  # ------------------------------------------------------------------
  criteria_heading = "Which criteria matter to your state?",
  criteria_subtitle = "Toggle off anything not relevant to your state to drop it from subsequent parts of the tool.",
  
  # ------------------------------------------------------------------
  #  PAGE 5 - WEIGHTS
  # ------------------------------------------------------------------
  weights_heading = "How much do those criteria matter?",
  weights_subtitle = "You'll need to define how much each of the criteria you selected matter to your state.",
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
  scoring_subtitle = "The final task is to 'score' each policy on the criteria you selected.",
  scoring_evidence_title = "Evidence — pick a policy to reference while you score it",
  scoring_all_filled = "All scores filled in — you're ready for the ranking.",
  scoring_no_criteria = "No criteria selected — go back and check at least one criterion.",
  group_of = "Group %d of %d",   # small heading and footer text on each group
  group_note = "Rate every policy on every criterion to finish this group.",
  group_prev = "Previous group",
  group_next = "Next group",
  card_weight_badge = "Weight %s",   # badge on each criterion card
  scoring_missing_one = "1 rating is still needed before you can continue.",
  scoring_missing_many = "%d ratings are still needed before you can continue.",
  criteria_count_one = "1 criterion",   # under each group tab
  criteria_count_many = "%d criteria",   # under each group tab
  
  # ---- Scoring page: reverse-scored criteria ----
  reverse_note_title = "The criteria in this group are rated in reverse",
  reverse_note_text = "For these criteria, a HIGHER rating means a WORSE outcome for the policy while None is the best the outcome.",
  reverse_hints = c(
    industry_pushback = "High = strong pushback expected. None = no pushback expected.",
    preemption = "High = local governments are blocked from stricter rules. None = they are free to act.",
    budget = "High = a large net cost. None = no net cost, or savings."), 
  # ------------------------------------------------------------------
  #  PAGE 7 - RANKING (REPORT AND CHARTS)
  # ------------------------------------------------------------------
  report_heading = "Policy comparison report",
  report_generated = "Generated",   # followed by the date
  report_generated_rest = "— this report summarizes how each policy you included was scored and weighed.",
  report_howto_title = "How to read this report",
  report_howto_1 = "The rankings below were generated by combining the relative importance of each criteria your team chose and the scores for each policy using local data, published evidence, and staff judgment.",
  report_howto_2 = "For each policy, the green box lists what increased the ranking and the red box lists what decreased the ranking. A gray box appears if anything is rated in a way that contributes nothing either way.",   # the two %d are the maximum score
  report_howto_4 = "The bottom of the report has a graphic that shows how the two policies compare.",
  report_chart_heading = "How the policies stack up",
  report_chart_hint = "Each bar shows a policy's total score out of a possible %d points — while %d is the max score, what really matters is how the policies compare to each other, so don't get too hung up on the specific numeric score. Segment colors show which criteria are driving that score; hover or tap a segment for its exact contribution.",   # the two %d are the maximum score
  results_empty = "Set your criteria, weights, and scores first to see a ranking.",
  results_bar_sub = "%.2f points",
  results_axis_max = "3 (max possible)",
  at_a_glance = "At a glance",   # box title on the report and eyebrow on the one-page summary
  report_top = "%s was ranked the highest.",   # %s name, %.2f score, %d maximum, %s = the "driven mainly by" phrase
  report_top_drivers = ", driven mainly by %s",
  report_low = "%s was ranked lowest.",
  report_low_drags = ", held back by %s",
  join_and = " and ",   # joins names in a list; keep the spaces
  report_tied = "%s are tied — there's not not a clear winner.",
  report_close = "%s are very close to each other — treat this ranking as a close call, not a clear winner.",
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
  next_lead = "Treat this ranking as a starting point, not a final answer. Remember, the goal of this tool is to help you weigh what matters to you, alongside evidence and policy expectations, so that your team can have more transparent, shared discussions.",
  next_steps_prompts = c(
    "Does the ranking match our gut sense? If not, why not?",
    "Are there criteria we should add, drop, or reweight before taking this further?",
    "Where could we use more information — which scores were guesses?",
    "What scores are we really confident on?",
    "Who else needs to weigh in before we move from analysis to a recommendation?"
  ),   # the discussion prompts, one per line
  # ------------------------------------------------------------------
  #  PAGE 9 - References and contact page
  # ------------------------------------------------------------------
  
  refs_heading = "References and contact",
  refs_subtitle = "The sources behind this tool, and who to contact with questions.",
  refs_box_title = "References",
  refs_list = c(
    "Author, A. (Year). Title of the source. <em>Journal or publisher</em>. <a href=\"https://example.org\" target=\"_blank\" rel=\"noopener\">Link</a>",
    "[Add reference 2 here]",
    "[Add reference 3 here]"
  ),
  contact_box_title = "Contact us",
  contact_lines = c(
    "<strong>Natalie Smith</strong>",
    "[Department of Health Policy and Management, University of Pittsburgh]",
    "Email: <a href=\"mailto:natsmith@pitt.edu\">natsmith@pitt.edu</a>"
  ), 
  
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
  cheer_groups_left_many = "{n} groups to go",  # keep {n}, 
  
  # ---- Boxed paragraph at the top of pages 4, 5 and 6 (leave the text "" to hide a box, can use \n in this section!!) ----
  criteria_box_title = "About this page",
  criteria_box_text = "This page includes 11 criteria that our research team identified through conversations with people like you working in state tobacco control programs. 
  \nIf any are not relevant to your state, you can toggle them off and they will be left out of the rest of the tool.",
  
  weights_box_title = "About this page",
  weights_box_text = "This page now asks how much each of the criteria you selected matter to your state. You have 100 points to allocate across the criteria. 
  \nWe've given you starting points, which were derived from a survey we did with 114 people like you working in state tobacco control programs. Give more points to the criteria that matter most in your state. The box below shows how many points are left.",
  
  scoring_box_title = "About this page",
  scoring_box_text = "On this page you now need to work through how each policy should be evaluated for each of the criteria you selected. We've done some for you, based on existing literature and evidence. You can see more about our sources below and in the 'References and contact' page. You can always change the pre-specified rankings. 
  \nRate every policy None, Low, Medium or High on each criterion, using local data, published evidence and your team's judgment. For a few criteria a higher rating means a worse outcome for the policy; the tool adjusts those scores for you.",
  

  # ---------------------------------------------------------------------
  # Save and resume (the "Save my progress" link)
  # ---------------------------------------------------------------------

  save_button = "Save my progress",
  save_modal_title = "Your progress link",
  save_modal_intro = "Copy this link and keep it: bookmark it, or email it to yourself. Opening it later brings you back to exactly where you are now.",
  save_copy = "Copy link",
  save_copied = "Link copied",
  save_modal_note = "Anyone with this link can see your answers, so share it only with people you trust. The link does not update by itself: if you keep working, save a new link.",
  save_close = "Close",
  restore_notice = "Welcome back! Your saved progress has been loaded.",
  restore_failed = "Sorry, that link could not be read, so you are starting from the beginning."
)

TXT$report_top_tied <- "%s tied for highest with %.2f out of %d points."
TXT$report_low_tied <- "%s tied for lowest with %.2f out of %d points."
TXT$report_all_tied <- "%s all tied with %.2f out of %d points."