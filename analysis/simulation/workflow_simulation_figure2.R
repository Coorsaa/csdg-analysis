# Figure 3. Render the two order-claim panels from the stored simulation results.
# From the analysis repository, run Rscript analysis/simulation/workflow_simulation_figure2.R
# Optional arguments: --input=<operating-characteristics CSV> --output-dir=<directory>
arg_value = function(name, default) {
  prefix = paste0("--", name, "=")
  args = commandArgs(trailingOnly = TRUE)
  matches = args[startsWith(args, prefix)]
  if (length(matches)) substring(matches[[1L]], nchar(prefix) + 1L) else default
}
input = arg_value("input", "analysis/simulation/results/workflow_round6/workflow_operating_characteristics.csv")
output_dir = arg_value("output-dir", dirname(input))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
base = file.path(output_dir, "workflow_simulation_main")
rates = read.csv(input, stringsAsFactors = FALSE)
sizes = c(300L, 1000L, 5000L)
methods = c(point = "Point estimates", careful_practice = "Unwidened interval", csdg = "CSDG (marginal permutation)")
rates = subset(rates, design == "K10" & dependence_rule == "narrow" & claim == "O" & stage == "explore")
figure_data = subset(rates, scenario == "S1+S2" & n %in% sizes & rule %in% names(methods) &
  quantity %in% c("among_true", "among_false"))
stopifnot(nrow(figure_data) == 18L)
figure_data$truth = sub("among_", "", figure_data$quantity)
figure_data$procedure = unname(methods[figure_data$rule])
figure_data[figure_data$rule == "point", c("lower", "upper")] = NA_real_
for (field in c("unresolved_true", "not_met_true", "unresolved_false", "not_met_false")) {
  figure_data[[field]] = NA_integer_
}
for (size in sizes) {
  declared = subset(figure_data, n == size & rule == "csdg")
  counts = subset(rates, n == size & scenario %in% c("S1", "S2") & rule == "csdg")
  stopifnot(sum(counts$numerator[counts$quantity == "not_met_in_stage"]) == 0L,
    sum(counts$numerator[counts$quantity == "among_boundary"]) == 0L,
    sum(declared$denominator) == 1000L,
    sum(declared$numerator) == sum(counts$numerator[counts$quantity == "met_in_stage"]))
  index = figure_data$n == size & figure_data$rule == "csdg"
  for (truth in c("true", "false")) {
    selected = declared[declared$truth == truth, ]
    figure_data[index, paste0("unresolved_", truth)] = selected$denominator - selected$numerator
    figure_data[index, paste0("not_met_", truth)] = 0L
  }
}
columns = c("n", "truth", "rule", "procedure", "numerator", "denominator", "estimate", "lower", "upper",
  "unresolved_true", "not_met_true", "unresolved_false", "not_met_false")
figure_data = figure_data[order(figure_data$truth, figure_data$rule, figure_data$n), columns]
write.csv(figure_data, paste0(base, "_data.csv"), quote = FALSE, row.names = FALSE, na = "")

draw = function() {
  old = par(mfrow = c(1, 2), mar = c(3.8, 3.8, 1.9, 0.8), oma = c(0, 0, 1.7, 0),
    family = "sans", xaxs = "i", yaxs = "i", mgp = c(1.8, 0.45, 0), tcl = -0.18,
    fg = "#343434", col.axis = "#343434", col.lab = "#343434", cex.axis = 0.93)
  on.exit(par(old))
  colors = c(careful_practice = "#5A5A5A", csdg = "#16476B")
  pch = c(careful_practice = 1, csdg = 16)
  for (truth in c("false", "true")) {
    top = if (truth == "false") 20 else 100
    ticks = seq(0, top, length.out = 5)
    plot.new()
    plot.window(c(0.73, 3.27), c(-0.035 * top, top))
    abline(h = ticks, col = "#E2E2E2", lwd = 0.65)
    axis(2, at = ticks, labels = paste0(ticks, "%"), las = 1, lwd = 0)
    rows = figure_data[figure_data$truth == truth & figure_data$rule == "csdg", ]
    stopifnot(all(rows$n == sizes))
    axis(1, at = 1:3, labels = format(sizes, big.mark = ",", trim = TRUE), lwd = 0)
    mtext(sprintf("(%d)", rows$denominator), 1, at = 1:3, line = 1.24, cex = 0.87)
    mtext("Sample size (proposed orders)", 1, line = 2.37, cex = 0.92)
    heading = if (truth == "false") "(a)  False orders declared" else "(b)  True orders declared"
    title(main = heading, adj = 0, line = 0.55, cex.main = 1.03)
    for (rule in names(colors)) {
      rows = figure_data[figure_data$truth == truth & figure_data$rule == rule, ]
      x = match(rows$n, sizes) + if (rule == "csdg") 0.045 else -0.045
      color = colors[[rule]]
      lo = 100 * rows$lower
      hi = 100 * rows$upper
      segments(x, lo, x, hi, col = color, lwd = 1)
      segments(x - 0.035, lo, x + 0.035, lo, col = color)
      segments(x - 0.035, hi, x + 0.035, hi, col = color)
      lines(x, 100 * rows$estimate, col = color, lwd = 1.4, lty = if (rule == "csdg") 1 else 2)
      points(x, 100 * rows$estimate, col = color, pch = pch[[rule]], cex = 1.03)
    }
  }
  par(fig = c(0, 1, 0, 1), mar = rep(0, 4), oma = rep(0, 4), new = TRUE)
  plot.new()
  legend("top", legend = unname(methods[names(colors)]), col = colors, lty = c(2, 1),
    pch = pch, lwd = 1.4, horiz = TRUE, bty = "n", cex = 0.98, x.intersp = 0.7)
}
pdf(paste0(base, ".pdf"), width = 6.5, height = 2.6, pointsize = 9.5, useDingbats = FALSE)
draw()
invisible(dev.off())
png(paste0(base, ".png"), width = 6.5, height = 2.6, units = "in", res = 300, pointsize = 9.5)
draw()
invisible(dev.off())
