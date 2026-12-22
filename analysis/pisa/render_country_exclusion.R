# Figure S2. School versus country holdout in the exploratory PISA sample.
# Run Rscript analysis/pisa/render_country_exclusion.R from the compendium root.
# Pass the primary PISA comparison CSV and the output directory as optional positional arguments.
args = commandArgs(trailingOnly = TRUE)
table_name = "pisa_loco_country_pv_comparison.csv"
primary = file.path("paper_artifacts/current/pisa/upload/tables", table_name)
supplied = file.path("baseline_evidence/STUDY_RESULTS/PISA/tables", table_name)
input = if (length(args)) args[1L] else if (file.exists(primary)) primary else supplied
folder = if (length(args) > 1L) args[2L] else "analysis/pisa/results/country_exclusion"
dir.create(folder, showWarnings = FALSE, recursive = TRUE)
p = read.csv(input)
countries = read.csv("supplement/pisa_country_counts.csv")
stopifnot(nrow(p) == 320L, all(table(p$held_out_group, p$outcome_id) == 1L),
  setequal(p$held_out_group, countries$code), setequal(p$outcome_id, paste0("PV", 1:10, "READ")),
  all(p$n_common_split_assessment == 1500L), all(p$n_loco_assessment == 1500L),
  max(abs(p$loco_rmse - p$common_split_oof_rmse - p$country_exclusion_penalty)) < 1e-10)
average = function(column, fun = mean) as.numeric(tapply(column, p$held_out_group, fun))
items = data.frame(code = sort(unique(p$held_out_group)),
  school = average(p$common_split_oof_rmse), country = average(p$loco_rmse),
  increase = average(p$country_exclusion_penalty),
  lo = average(p$country_exclusion_penalty, min), hi = average(p$country_exclusion_penalty, max))
items$name = countries$country[match(items$code, countries$code)]
items = items[order(-items$increase), ]
ink = "#192734"
blue = "#184F95"
grey = "#536370"
grid = "#DCE3E8"
whisker = "#628BB8"
start = function(name, height) {
  path = file.path(folder, paste0(name, ".pdf"))
  if (isTRUE(capabilities("aqua"))) {
    grDevices::quartz(type = "pdf", file = path, width = 6.5, height = height/72, pointsize = 10,
      family = "Arial", bg = "white", title = "Reading prediction with the target country held out")
  } else {
    cairo_pdf(path, width = 6.5, height = height/72, pointsize = 10, family = "sans", bg = "white")
  }
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", lend = 1)
  plot.new()
  plot.window(xlim = c(0, 468), ylim = c(height, 0))
}
txt = function(x, y, what, size = 9, col = ink, align = 0, bold = FALSE) {
  text(x, y, what, adj = c(align, .5), font = if (bold) 2 else 1, col = col, cex = size/10)
}
line = function(x, y, x2, y2, color = grid, width = .6, style = 1) {
  segments(x, y, x2, y2, col = color, lwd = width / .75, lty = style)
}
dot = function(x, y, r = 2.4) points(x, y, pch = 21, cex = r / 2.78, bg = blue, col = blue, lwd = .5)
fmt = function(z) sprintf("%.2f", z)

# All plotted ranks and labels follow the mean of ten within-country RMSE differences.
stopifnot(nrow(items) == 32L, !anyNA(items), all(items$lo > -0.5), all(items$hi < 10))
start("pisa_country_exclusion", 214)
txt(1, 7, "Change in RMSE (reading-score points)", 9.5, ink, 0, TRUE)
dot(257, 7)
txt(264, 7, "Mean", 9)
line(306, 7, 319, 7, whisker, 1.1)
line(c(306, 319), 5, c(306, 319), 9, whisker, .9)
txt(325, 7, "Range across ten plausible values", 8.8)
ordered = items[32:1, ]
xx = seq(31, 455, length.out = 32)
ys = function(z) 171 - 14.1 * z
t = seq(0, 10, 2)
line(23, ys(t), 462, ys(t), grid, .6)
line(23, ys(0), 462, ys(0), grey, .7)
txt(16, ys(t), t, 8.65, grey, 1)
line(xx, ys(ordered$lo), xx, ys(ordered$hi), whisker, 1.2)
for (v in list(ordered$lo, ordered$hi)) line(xx - 2, ys(v), xx + 2, ys(v), whisker, .95)
dot(xx, ys(ordered$increase), 2.65)
for (j in 30:32) {
  right = xx[j] - (33 - j) * 15
  top = ys(ordered$increase[j]) + c(6.7, 0, 0)[j - 29]
  line(right + 4, top, xx[j]-6, ys(ordered$increase[j]), whisker, .7)
  txt(right, top, paste(ordered$name[j], fmt(ordered$increase[j])), 9.3, blue, 1, TRUE)
}
m = median(ordered$increase)
txt(36, 55, sprintf("The median increase was %.2f reading points.", m), 9.7, ink, 0, TRUE)
txt(36, 72, sprintf("In %d countries, the mean increase was less than one point.", sum(ordered$increase < 1)), 9.2, grey)
mid = mean(xx[16:17])
line(36, 88, mid, 88, grid, .8)
line(mid, 88, mid, ys(m)-5, grey, .7, "33")
ranks = c(1, 5, 10, 15, 20, 25, 30, 32)
txt(xx[ranks], 184, ranks, 8.65, grey, .5)
txt(242, 203, "Countries ordered by mean increase in prediction error", 9.5, ink, .5)
invisible(dev.off())
