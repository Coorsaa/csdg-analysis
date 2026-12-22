# Figure 4. Render the two order-claim panels from the stored simulation results.
# From the analysis repository, run Rscript analysis/simulation/render_workflow_simulation.R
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

# Point estimates endorse every proposed order by construction. Only the two
# interval procedures need to be plotted, with the same denominator in each pair.
rules = c("careful_practice", "csdg")
panels = c("false" = "Incorrect orders endorsed", "true" = "Correct orders endorsed")
scale_top = c("false" = 0.2, "true" = 1)
rows = function(status, method) {
  figure_data[figure_data$truth == status & figure_data$rule == method, ]
}
for (status in names(panels)) {
  point = rows(status, "point")
  stopifnot(nrow(point) == length(sizes), all(point$n == sizes), all(point$estimate == 1))
  for (method in rules) {
    d = rows(status, method)
    stopifnot(nrow(d) == length(sizes), all(d$n == sizes), all(d$denominator == point$denominator),
      all(abs(d$estimate - d$numerator / d$denominator) < 1e-12),
      all(d$lower >= 0 & d$lower <= d$estimate & d$estimate <= d$upper),
      all(d$upper <= scale_top[[status]]))
  }
}

draw = function(format) {
  filename = paste0(base, ".", format)
  quartz = isTRUE(capabilities("aqua"))
  if (format == "png") {
    png(filename, width = 6.5, height = 182 / 72, units = "in", res = 300, pointsize = 10,
      family = if (quartz) "Arial" else "sans", bg = "white")
  } else if (quartz) {
    grDevices::quartz(type = "pdf", file = filename, width = 6.5, height = 182 / 72, pointsize = 10,
      family = "Arial", bg = "white", title = "Endorsing the order of the two leading predictors")
  } else {
    grDevices::cairo_pdf(filename, width = 6.5, height = 182 / 72, pointsize = 10,
      family = "sans", bg = "white")
  }
  on.exit(dev.off())
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", lend = 1)
  plot.new()
  plot.window(xlim = c(0, 468), ylim = c(182, 0))

  ink = "#192734"
  grey = "#536370"
  grid = "#DCE3E8"
  blue = "#184F95"
  colors = c(careful_practice = grey, csdg = blue)
  label = function(x, y, value, size = 9.5, col = ink, bold = FALSE, align = 0) {
    text(x, y, value, adj = c(align, 0.5), font = if (bold) 2 else 1, col = col, cex = size / 10)
  }
  marker = function(x, y, method) {
    color = colors[[method]]
    diamond = method == "csdg"
    points(x, y, pch = if (diamond) 23 else 21, bg = if (diamond) color else "white",
      col = color, cex = if (diamond) 0.94 else 0.9, lwd = 1.5)
  }

  centers = c(52, 93, 134)
  label(21, 23, "Sample\nsize", 8.6, bold = TRUE, align = 0.5)
  label(21, centers, format(sizes, big.mark = ",", trim = TRUE), 10, bold = TRUE, align = 0.5)
  separators = centers[-1] - diff(centers) / 2
  segments(1, separators, 467, separators, col = grid, lwd = 0.8)
  for (p in seq_along(panels)) {
    status = names(panels)[p]
    origin = 48 + 216 * (p - 1)
    x = function(rate) origin + 4 + 139 * rate / scale_top[[status]]
    ticks = seq(0, scale_top[[status]], length.out = 5)
    label(origin, 9, letters[p], 11, blue, TRUE)
    label(origin + 14, 9, panels[p], 11, bold = TRUE)
    segments(x(ticks), 33, x(ticks), 151, col = grid, lwd = 0.8)
    label(x(ticks), 24, sprintf("%.0f%%", 100 * ticks), 8.5, grey, align = 0.5)
    label(origin + 177, 24, "Count", 8.5, grey, align = 0.5)
    for (i in seq_along(rules)) {
      method = rules[i]
      d = rows(status, method)
      y = centers + c(-7.7, 7.7)[i]
      color = colors[[method]]
      segments(x(d$lower), y, x(d$upper), y, col = color, lwd = 1.7)
      for (bound in list(d$lower, d$upper)) {
        segments(x(bound), y - 2.6, x(bound), y + 2.6, col = color, lwd = 1.4)
      }
      marker(x(d$estimate), y, method)
      label(origin + 174, y, d$numerator, 9.5, color, TRUE, align = 1)
      label(origin + 176, y, paste0("/ ", d$denominator), 9)
    }
  }
  for (i in seq_along(rules)) {
    key = c(118, 237)[i]
    marker(key, 170, rules[i])
    label(key + 9, 170, methods[[rules[i]]])
  }
}
draw("pdf")
draw("png")
