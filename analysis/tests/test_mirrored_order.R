# Verify the analysis rule with synthetic fold scores and the public application contrasts.
source("analysis/shared/interval_rule.R")
tie = .tie_rule(character())
stopifnot(identical(.tie_rule_applies(.16, c(1, 1.5, 2, 3), tie = tie), c(TRUE, TRUE, FALSE, FALSE)))

# In both orientations a negative or zero winner, a tie, an unknown direction, or two
# passing contrasts must leave the order open. A positive winner can beat a negative PFI.
first  = c(3, 1, -1, -2, 0, 1, 1, 2, 1, 3, NA)
second = c(1, 3, -3, -3, -1, -1, 1, 3, 2, 1, 1)
forward = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE)
reverse = c(FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, NA, FALSE)
expected = c("supported", "contradicted", "open", "open", "open", "supported", rep("open", 5))
swapped = c("contradicted", "supported", "open", "open", "open", "contradicted", rep("open", 5))
stopifnot(identical(.mirrored_order(forward, reverse, first, second), expected),
  identical(.mirrored_order(reverse, forward, second, first), swapped),
  identical(.order_from_contrasts(forward, reverse, first - 2 * second, second - 2 * first), expected),
  identical(.tie_rule_status("supported", "supported", "supported", tie, 4, 1), "open (tie rule)"),
  identical(.tie_rule_status("supported", "open", "supported", .tie_rule("--tie-rule=open"), 1, -5),
    "open (tie rule)"),
  identical(.tie_rule_status("supported", "supported", "contradicted", .tie_rule("--tie-rule=none"), 4, 1),
    "contradicted"))

wf = new.env()
wf$commandArgs = function(trailingOnly = FALSE) "--mode=none"
sys.source("analysis/simulation/workflow_simulation_round6.R", envir = wf)
fold_scores = function(means, noise = 0, rho = .5) {
  p = length(means)
  scores = matrix(rep(means, each = 10L), nrow = 10L, dimnames = list(NULL, names(means)))
  raw = array(scores, c(10L, p, 20L), dimnames = list(NULL, names(means), NULL))
  raw = raw + rep(c(noise, -noise), each = length(scores))
  correlations = matrix(rho, p, p, dimnames = list(names(means), names(means)))
  diag(correlations) = 1
  list(P = scores, raw = raw, cor = correlations, folds = 10L, n_train = 900L, n_test = 100L,
    loss_baseline = 2, loss = 1)
}
order_claim = list(kind = "order", first = "A", second = "B")
for (means in list(c(A = -1, B = -3), c(A = -2, B = -3), c(A = 0, B = -1))) {
  check = wf$check_claim(fold_scores(means), order_claim)
  stopifnot(check$content_ratio_1 == "open", check$content_ratio_2 == "open",
    check$content_ratio_2_precision == "open",
    !wf$check_claim(fold_scores(means, noise = .125), order_claim)$ratio_blocked)
}
for (means in list(c(A = 3, B = 1), c(A = 1, B = 3))) {
  check = wf$check_claim(fold_scores(means, noise = .125), order_claim)
  stopifnot(check$ratio_blocked, check$content_ratio_2_precision == "open",
    check$content_ratio_2 == if (means[1] > means[2]) "supported" else "contradicted")
}

# The first named predictor passes, but its negative partner cannot establish a rank.
cv = fold_scores(c(A = 4, B = -1, C = -3))
top = wf$check_claim(cv, list(kind = "top_k", predictors = c("A", "B")))
set_claim = function(f) list(kind = "relies_mainly", predictors = c("A", "B"), factor = f)
stopifnot(top$tie_comparisons == 2L, top$pair_ratio_2 == "supported", top$content_ratio_2 == "open",
  wf$check_claim(cv, set_claim(1.5))$content_ratio_2 == "open")
for (f in c(2, 3)) {
  direct = wf$check_claim(cv, set_claim(f))
  stopifnot(is.null(direct$ratio_comparisons), direct$content_2 == "supported", !direct$ratio_blocked)
}

# Reproduce how the workflow retains both stages and applies the rule to the stored comparisons.
stages = function(check) {
  check$escalated = FALSE
  check$precise_after = check$precise
  check$assessment_2_before = check$assessment_2_precision
  check$content_2_before = check$content_2_precision
  data.table::as.data.table(c(wf$stage_columns(check, "explore"), wf$stage_columns(check, "confirm"),
    list(explore_dependent_narrow = TRUE, confirm_dependent_narrow = TRUE)))
}

# The precise simple reversal stops the simulation at 20 shuffles. The mirrored contrast
# still fails the precision check, so the workflow must keep this order open.
cv = fold_scores(c(A = 1, B = 3), noise = .01)
offset = rep(c(-.05, .05), 5)
shift = cbind(offset, 2 * offset)
cv$P = cv$P + shift
cv$raw = cv$raw + as.vector(shift)
reverse_check = wf$check_claim(cv, order_claim)
stored = stages(reverse_check)
stopifnot(!reverse_check$escalate, reverse_check$ratio_blocked,
  reverse_check$content_ratio_2 == "contradicted", reverse_check$content_ratio_2_precision == "open",
  stored$confirm_content_ratio_2 == "open", !"confirm_content_ratio_default_2" %in% names(stored),
  wf$apply_dependence_rule(stored, "narrow")$confirm_assessment_2 == "unresolved")

# Only A is flagged. Its association with C cannot remove B's independent reversal against C.
cv = fold_scores(c(A = .8, B = .1, C = .3), rho = 0)
cv$cor["A", "C"] = cv$cor["C", "A"] = .8
for (claim in list(list(kind = "top_k", predictors = c("A", "B")), set_claim(1.5))) {
  check = wf$check_claim(cv, claim)
  stopifnot(identical(check$flagged_named, "A"),
    wf$script_property_statuses(check, TRUE, "default", TRUE)$content == "contradicted")
  mixed = data.table::rbindlist(list(stored, stages(check)), fill = TRUE)
  result = wf$apply_dependence_rule(mixed, "narrow")
  stopifnot(identical(result$confirm_assessment_default_2, c("unresolved", "not_met")))
}

# An independent overlapping-index check can keep a PISA comparison open.
archive = read.csv("analysis/sensitivity/results/tie_rule_applications/comparisons.csv")
decision = with(archive, .tie_rule_status(ratio_status, reverse_status, status_none, tie,
  ratio_estimate, reverse_estimate))
stopifnot(nrow(archive) == 555L, all(decision == archive$status_ratio |
  archive$status_ratio == "open (overlapping index)"))
