# Figures for the PISA application, from the aggregates written by analysis/pisa/ses_reanalysis.R:
# - Figure 2 (pisa_ses_figure.pdf): PFI of the socioeconomic indices permuted jointly, as the block of the main analysis
#   (ESCS, parental occupation, home possessions) and as the complete family of all eight indices, for the four learners;
# - archived individual-predictor plot (pisa_individual_pfi.pdf): PFI of the individual predictors in any learner's top five, one column per
#   learner, with each learner's top five marked and ranked.
# Points are means over the 10 plausible values; whiskers are minimum and maximum across plausible values (not
# confidence intervals). pisa_ses_figure_source.csv keeps its earlier format: panel a = archived individual-predictor plot; panel b = the block
# and complete family of Figure 2 and the two refit designs, which Supplement B reports in a table.
# Usage (from the repository root): Rscript analysis/pisa/render_ses_figure.R [stage] [--results-dir=DIR] [--output-dir=DIR]
# Needs ggplot2 3.5.0 or later (legend.location).

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})
source("analysis/shared/study_helpers.R")
args = commandArgs(trailingOnly = TRUE)
option = function(name, default) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
positional = args[!startsWith(args, "--")]
stage = if (length(positional)) positional[[1L]] else "exploratory"
result_dir = file.path(option("results-dir", "analysis/pisa/results/ses_reanalysis"), stage)
output_dir = option("output-dir", result_dir)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
pfi = fread(file.path(result_dir, "pfi_summary.csv"))

learner_levels = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
learner_labels = setNames(c("XGBoost", "Random forest", "Linear regression", "Ridge regression"), learner_levels)
labels = c(METASPAM = "Assessing credibility", METASUM = "Summarizing strategies",
  SCREADCOMP = "Perceived reading competence", SCREADDIFF = "Perceived reading difficulty",
  JOYREAD = "Enjoyment of reading", UNDREM = "Understanding and remembering",
  ESCS = "Index of economic, social, and cultural status", HOMEPOS = "Home possessions", WEALTH = "Family wealth",
  ST001D01T = "Grade", LANGN = "Language at home")
short_labels = labels
short_labels[["ESCS"]] = "ESCS" # the main text introduces the acronym

# Print style: Arial at 7.5 to 8 pt; the grouping that measurement and data requires (complete
# family) in the CSDG encoding (blue, filled, white ring), the grouping behind the point-estimate claim (block) in the
# point-estimate encoding (open light-gray circle); warm neutral inks and grid.
col_required = "#184f95"
col_naive = "#a3a29c"
col_band = "#e6e5e0"
col_grid = "#e6e5e0"
col_ink = "#0b0b0b"
col_ink2 = "#52514e"
col_context = "#898781" # 3.6:1 on white; the context dots carry no value labels
font = "Arial"
x_title = "PFI: increase in held-out RMSE (reading-score points)"

summarize = function(table) {
  # Every learner and group must have all 10 plausible values.
  stopifnot(table[, uniqueN(outcome_id), by = .(learner, feature_group)]$V1 == 10L)
  table[, .(mean = mean(mean_importance), low = min(mean_importance), high = max(mean_importance)),
    by = .(learner, feature_group)]
}
theme_figure = function() {
  theme_minimal(base_size = 8, base_family = font) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = col_grid, linewidth = 0.25),
      axis.text.y = element_text(colour = col_ink, size = 8), axis.text.x = element_text(colour = col_ink2, size = 7.5),
      axis.title = element_text(colour = col_ink, size = 8), axis.title.x = element_text(margin = margin(t = 4)),
      axis.ticks = element_blank(), strip.text = element_text(colour = col_ink, size = 8, hjust = 0, margin = margin(b = 3)),
      legend.position = "top", legend.justification = "left", legend.location = "plot",
      legend.text = element_text(colour = col_ink, size = 8, margin = margin(l = 3)),
      legend.key.spacing.x = unit(16, "pt"), legend.key.width = unit(10, "pt"),
      legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(3, "pt"), plot.margin = margin(2, 4, 2, 2))
}
save_figure = function(plot, name, width, height) {
  ggsave(file.path(output_dir, paste0(name, ".pdf")), plot, width = width, height = height, device = .analysis_pdf, bg = "white")
  ggsave(file.path(output_dir, paste0(name, ".png")), plot, width = width, height = height, dpi = 300, bg = "white")
}

# Figure 2: block against complete family -------------------------------------------------------------------------
ses = summarize(pfi[design == "full" & feature_group %in% c("socioeconomic_joint_block", "ses_family")])
stopifnot(nrow(ses) == 8L, setequal(ses$learner, learner_levels))
ses[, design := factor(fifelse(feature_group == "ses_family", "family", "block"), levels = c("block", "family"))]
ses[, learner_label := factor(learner_labels[learner], levels = rev(learner_labels))]
pairs = dcast(ses, learner + learner_label ~ design, value.var = "mean")
ses = merge(ses, pairs[, .(learner, block, family)], by = "learner")
setorder(ses, design) # complete-family points are drawn last, on top of a nearby block point
# Each value label sits outside its learner's pair: the smaller value left of its whisker, the larger right of it.
ses[, larger := fifelse(design == "block", block >= family, family > block)]
ses[, `:=`(label = formatC(mean, format = "f", digits = 1L), label_x = fifelse(larger, high + 0.25, low - 0.25),
  label_hjust = fifelse(larger, 0, 1))]
design_labels = c(block = "Block: ESCS, parental occupation, home possessions",
  family = "Complete family: all eight socioeconomic indices")
limit_3 = max(16, ceiling(max(ses$high) + 1.1)) # room for the value label right of the largest whisker

figure_3 = ggplot(ses, aes(y = learner_label)) +
  geom_segment(data = pairs, aes(x = block, xend = family, yend = learner_label), colour = col_band, linewidth = 1.5) +
  geom_linerange(data = ses[design == "block"], aes(xmin = low, xmax = high), colour = col_naive, linewidth = 0.35) +
  geom_linerange(data = ses[design == "family"], aes(xmin = low, xmax = high), colour = col_required, linewidth = 0.35) +
  geom_point(aes(x = mean, colour = design, fill = design, shape = design), size = 2.6, stroke = 0.6) +
  geom_text(aes(x = label_x, label = label, hjust = label_hjust), family = font, size = 8 / .pt,
    colour = ifelse(ses$design == "family", col_ink, col_ink2)) +
  scale_colour_manual(values = c(block = col_naive, family = "white"), labels = design_labels, name = NULL) +
  scale_fill_manual(values = c(block = "white", family = col_required), labels = design_labels, name = NULL) +
  scale_shape_manual(values = c(block = 21L, family = 21L), labels = design_labels, name = NULL) +
  scale_x_continuous(limits = c(0, limit_3), breaks = seq(0, limit_3, by = 5), expand = expansion(mult = 0.005)) +
  labs(x = x_title, y = NULL) +
  theme_figure()
save_figure(figure_3, "pisa_ses_figure", width = 6.5, height = 1.75)

# archived individual-predictor plot: individual predictors, one column per learner -----------------------------------------------------------
blocks = c("socioeconomic_joint_block", "ses_family", "homepos_family")
individual = summarize(pfi[design == "full" & !feature_group %in% blocks])
individual[, rank := frank(-mean, ties.method = "first"), by = learner]
shown = unique(individual[rank <= 5L, feature_group])
stopifnot(all(shown %in% names(labels)))
individual = individual[feature_group %in% shown]
order_groups = individual[learner == "xgboost"][order(-mean), feature_group]
order_groups = c(order_groups[order_groups %in% shown], setdiff(shown, order_groups))
individual[, `:=`(predictor = factor(short_labels[feature_group], levels = rev(short_labels[order_groups])),
  learner_label = factor(learner_labels[learner], levels = learner_labels), top = rank <= 5L)]

limit_s3 = ceiling(max(individual$high)) + 1.2 # room for the rank label right of the largest whisker
figure_s3 = ggplot(individual, aes(x = mean, y = predictor)) +
  geom_linerange(aes(xmin = low, xmax = high, colour = top), linewidth = 0.35) +
  geom_point(aes(colour = top, size = top)) +
  geom_text(data = individual[top == TRUE], aes(x = high + 0.45, label = rank), hjust = 0, family = font,
    size = 7.5 / .pt, colour = col_ink2) +
  facet_wrap(~learner_label, nrow = 1L) +
  scale_colour_manual(values = c(`TRUE` = col_ink, `FALSE` = col_context), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 2.1, `FALSE` = 1.5), guide = "none") +
  scale_x_continuous(limits = c(0, limit_s3), breaks = seq(0, limit_s3, by = 4), expand = expansion(mult = c(0.02, 0))) +
  labs(x = x_title, y = NULL) +
  theme_figure() +
  theme(panel.spacing.x = unit(18, "pt"))
save_figure(figure_s3, "pisa_individual_pfi", width = 6.5, height = 2.45)

# Plotted values, in the earlier format (also used by tuned_learners.R) ----------------------------------------------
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
