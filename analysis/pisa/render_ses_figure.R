# PISA reading-error contrasts (Figure 3) and ranks of the individual predictors (Figure S1).
# From the compendium root: Rscript analysis/pisa/render_ses_figure.R
# Optional: [stage] [--results-dir=DIR] [--output-dir=DIR]
suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
option = function(name, default) {
  prefix = paste0("--", name, "=")
  value = args[startsWith(args, prefix)]
  if (length(value)) substring(value[1L], nchar(prefix) + 1L) else default
}
positional = args[!startsWith(args, "--")]
stage = if (length(positional)) positional[[1L]] else "exploratory"
result_dir = file.path(option("results-dir", "analysis/pisa/results/ses_reanalysis"), stage)
output_dir = option("output-dir", result_dir)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
pfi = fread(file.path(result_dir, "pfi_summary.csv"))
models = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
learners = c("XGBoost", "Random forest", "Linear regression", "Ridge regression")
stopifnot(all(pfi$stage == stage), all(pfi$loss == "rmse"),
  !anyDuplicated(pfi[, .(design, learner, outcome_id, feature_group)]))
labels = c(METASPAM = "Assessing credibility", METASUM = "Summarizing strategies",
  SCREADCOMP = "Perceived reading competence", SCREADDIFF = "Perceived reading difficulty",
  JOYREAD = "Enjoyment of reading", UNDREM = "Understanding and remembering",
  ESCS = "Index of economic, social, and cultural status", HOMEPOS = "Home possessions", WEALTH = "Family wealth",
  ST001D01T = "Grade", LANGN = "Language at home")
short_labels = labels
short_labels["ESCS"] = "ESCS"
summarize = function(table) {
  stopifnot(all(table[, .N, by = .(learner, feature_group)]$N == 10L),
    setequal(table$outcome_id, paste0("PV", 1:10, "READ")))
  table[, .(mean = mean(mean_importance), low = min(mean_importance), high = max(mean_importance)),
    by = .(learner, feature_group)]
}

# Rank the 41 individual predictors in each learner before selecting the rows to display.
blocks = c("socioeconomic_joint_block", "ses_family", "homepos_family")
individual = summarize(pfi[design == "full" & !feature_group %in% blocks])
stopifnot(setequal(individual$learner, models), all(table(individual$learner) == 41L),
  all(table(individual$feature_group) == length(models)))
individual[, rank := frank(-mean, ties.method = "first"), by = learner]
shown = unique(individual[rank <= 5L, feature_group])
individual = individual[feature_group %in% shown]
ids = individual[learner == models[1]][order(rank), feature_group]
ranks = dcast(individual, feature_group ~ learner, value.var = "rank")
ranks = as.matrix(ranks[match(ids, feature_group), ..models])
stopifnot(all(ids %in% names(labels)), all(colSums(ranks <= 5L) == 5L))

# Means and descriptive ranges across plausible values, including the two refits in Supplement B.
socio = rbindlist(list(
  summarize(pfi[design == "full" & feature_group == "socioeconomic_joint_block"])[,
    label := "Block: ESCS, parental occupation, home possessions"],
  summarize(pfi[design == "full" & feature_group == "ses_family"])[, label := "All eight socioeconomic indices"],
  summarize(pfi[design == "composite_only" & feature_group == "ESCS"])[, label := "ESCS only (refit)"],
  summarize(pfi[design == "components_only" & feature_group == "ses_components"])[,
    label := "Six component indices only (refit)"]
))
fwrite(rbind(individual[, .(panel = "a", learner, feature_group,
  label = paste0(labels[feature_group], " (", feature_group, ")"), mean, low, high)],
  socio[, .(panel = "b", learner, feature_group, label, mean, low, high)]),
  file.path(output_dir, "pisa_ses_figure_source.csv"))

by_model = function(group) socio[feature_group == group][match(models, learner)]
three = by_model("socioeconomic_joint_block")
eight = by_model("ses_family")
stopifnot(identical(three$learner, models), identical(eight$learner, models))
ink = "#192734"
grey = "#536370"
blue = "#184F95"
grid = "#DCE3E8"

# Both figures are 6.5 inches wide. All coordinates are in points from the upper left.
render = function(name, height, draw, format) {
  path = file.path(output_dir, paste0(name, ".", format))
  quartz = isTRUE(capabilities("aqua"))
  if (format == "png") {
    png(path, width = 6.5, height = height / 72, units = "in", res = 300, pointsize = 10,
      family = if (quartz) "Arial" else "sans", bg = "white")
  } else if (quartz) {
    grDevices::quartz(type = "pdf", file = path, width = 6.5, height = height / 72, pointsize = 10,
      family = "Arial", bg = "white", title = "PISA reading proficiency")
  } else {
    cairo_pdf(path, width = 6.5, height = height / 72, pointsize = 10, family = "sans", bg = "white")
  }
  on.exit(dev.off())
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", lend = 1, ljoin = 1)
  plot.new()
  plot.window(xlim = c(0, 468), ylim = c(height, 0))
  draw()
}
label = function(x, y, what, size = 9.5, colour = ink, face = 1, align = 0) {
  text(x, y, what, adj = c(align, .5), font = face, col = colour, cex = size / 10)
}
rule = function(x, y, u, v, colour = grid, weight = .55) {
  segments(x, y, u, v, col = colour, lwd = weight / .75)
}
marker = function(x, y, group) {
  colour = c(grey, blue)[group]
  points(x, y, pch = c(21, 22)[group], cex = c(2.65, 2.55)[group] / 2.78,
    col = colour, bg = c("white", blue)[group], lwd = 1.05 / .75)
}

draw_groups = function() {
  marker(109, 9, 1)
  label(118, 9, "Three indices", 9.2, grey, 2)
  marker(218, 9, 2)
  label(227, 9, "All eight indices", 9.2, blue, 2)
  label(329, 9, "Range across plausible values", 8.6, grey)
  rule(314, 9, 325, 9, grey, 1.15)
  for (xx in c(314, 325)) rule(xx, 6.5, xx, 11.5, grey, .85)

  limit = max(16, 4 * ceiling((max(three$high, eight$high) + 1.1) / 4))
  ticks = seq(0, limit, length.out = 5)
  x = function(z) 109 + z * 339.2 / limit
  rows = c(35, 64, 93, 122)
  rect(1, 79, 467, 107, col = "#EDF3F9", border = NA)
  rule(x(ticks), 20, x(ticks), 137)
  for (i in seq_along(models)) {
    y = rows[i]
    label(3, y, learners[i], 9.6, ink, if (models[i] == "ridge_fixed") 2 else 1)
    rule(x(three$mean[i]), y - 5, x(eight$mean[i]), y + 5, "#AEC0CF", 1.05)
    # Offset the rows so even near-equal estimates and their ranges remain visible.
    for (j in 1:2) {
      d = list(three, eight)[[j]][i]
      colour = c(grey, blue)[j]
      yi = y + c(-5, 5)[j]
      rule(x(d$low), yi, x(d$high), yi, colour, 1.06)
      for (z in c(d$low, d$high)) rule(x(z), yi - 2.35, x(z), yi + 2.35, colour, .83)
      marker(x(d$mean), yi, j)
      right = (three$mean[i] > eight$mean[i]) == (j == 1)
      lx = if (right) x(d$high) + 6 else x(d$low) - 6
      label(lx, yi, sprintf("%.1f", d$mean), 9.1, colour, j, if (right) 0 else 1)
    }
  }
  label(x(ticks), 146, ticks, 8.5, grey, 1, .5)
  label(278, 163, "Increase in held-out RMSE (reading-score points)", 9.6, ink, 1, .5)
}

draw_ranks = function() {
  socioeconomic = c("ESCS", "HOMEPOS", "WEALTH")
  pale = "#E1EDF9"
  middle = "#A8CAEF"
  starts = 144 + (0:3) * 81
  label(3, 8, "Rank by mean importance", 9.15, ink, 2)
  label(starts + 38, 8, learners, 8.9, ink, 2, .5)
  rule(2, 17, 465, 17, "#A5B3BF", .65)
  for (i in seq_along(ids)) {
    ses = ids[i] %in% socioeconomic
    first = all(ranks[i, ] == 1)
    y = 29 + (i - 1) * 178 / length(ids)
    label(3, y, short_labels[ids[i]], 9.1, if (ses || first) blue else ink,
      if (first) 2 else if (ses) 3 else 1)
    for (j in seq_along(models)) {
      r = ranks[i, j]
      x = starts[j]
      bg = if (r == 1) blue else if (r > 5) "#F4F6F8" else if (ses) middle else pale
      fg = if (r == 1) "white" else if (r > 5) grey else if (ses) "#102F55" else blue
      dy = 89 / length(ids) - .95
      rect(x, y - dy, x + 76, y + dy, col = bg, border = NA)
      label(x + 38, y, r, if (r <= 5) 10 else 8.8, fg, if (r <= 5) 2 else 1, .5)
    }
  }
  rule(2, 201, 465, 201, "#A5B3BF", .65)
  label(3, 210, "Ranks among 41 predictors", 8.7)
  rect(150, 205.8, 160, 214.2, col = blue, border = NA)
  label(164, 210, "First", 8.7)
  rect(205, 205.8, 215, 214.2, col = pale, border = NA)
  label(219, 210, "Ranks 2–5", 8.7)
  rect(284, 205.8, 294, 214.2, col = middle, border = NA)
  label(298, 210, "Socioeconomic indices in the top five", 8.7)
}
for (format in c("pdf", "png")) {
  render("pisa_ses_figure", 171, draw_groups, format)
  render("pisa_individual_pfi", 217, draw_ranks, format)
}
