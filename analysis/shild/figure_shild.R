# Figure 2. SHILD item importance and the paired comparisons for Statements (a) and (b).
# Run Rscript analysis/shild/figure_shild.R from the compendium root.
# Optional arguments: --root=<compendium> --output-dir=<directory>
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default) {
  prefix = paste0("--", name, "=")
  hit = args[startsWith(args, prefix)]
  if (length(hit)) substring(hit[[1L]], nchar(prefix) + 1L) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
results = file.path(root, "analysis/shild/results")
output_dir = arg_value("output-dir", file.path(results, "claim_extensions"))
read_result = function(name) read.csv(file.path(results, paste0(name, ".csv")))

# The initial 20 shuffles per item and fold suffice for the direct comparison.
# The twofold comparisons use the precision check with 500 shuffles for D2, D8 and E17.
items = read_result("claim_extensions/importance_item_means")
items = items[order(-items$mean_pfi), ]
direct = subset(read_result("round6/pfi_stronger_claim_summary"),
  design == "(i) 10 folds of the article" & source == "primary run, 2 x 10 permutations pooled")
pair = read_result("round6/pfi_escalation_comparisons")
margin = direct$delta
stopifnot(nrow(items) == 27L, !anyDuplicated(items$item), all(is.finite(items$mean_pfi)),
  identical(items$item[1:3], c("A2", "D2", "M8")), nrow(direct) == 1L,
  direct$n_fits == 10L, direct$n_permutations == 20L,
  abs(direct$difference - (items$mean_pfi[1L] - items$mean_pfi[2L])) < 1e-12,
  round(margin, 4) == 0.0011, direct$lower < 0, direct$upper > margin, direct$assessment == "unresolved",
  nrow(pair) == 50L, all(pair$factor == 2L), all(pair$lower > margin), all(pair$status == "supported"))

# Select the lowest lower limit for each leader from all 25 comparisons.
closest = do.call(rbind, lapply(c("A2", "D2"), function(id) {
  d = pair[pair$predictor == id, ]
  stopifnot(nrow(d) == 25L, setequal(d$versus, items$item[3:27]))
  d[which.min(d$lower), ]
}))
estimate = c(closest$estimate, direct$difference)
lower = c(closest$lower, direct$lower)
upper = c(closest$upper, direct$upper)
stopifnot(all(closest$versus == "M8"), all(lower < estimate), all(estimate < upper))

draw_shild = function(filename) {
  previous_device = dev.cur()
  if (isTRUE(capabilities("aqua"))) {
    grDevices::quartz(type = "pdf", file = filename, width = 6.5, height = 197 / 72, pointsize = 10,
      family = "Arial", bg = "white", title = "Item importance and paired differences in SHILD")
  } else {
    grDevices::cairo_pdf(filename, width = 6.5, height = 197 / 72, pointsize = 10,
      family = "sans", bg = "white")
  }
  if (dev.cur() == previous_device) stop("Could not open a PDF device for ", filename)
  on.exit(dev.off())
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", lend = 1, ljoin = 1)
  plot.new()
  plot.window(xlim = c(0, 468), ylim = c(197, 0))
  ink = "#192734"
  grey = "#536370"
  grid = "#DCE3E8"
  blue = "#184F95"
  label = function(x, y, value, size = 9.5, col = ink, bold = FALSE, align = 0) {
    text(x, y, value, adj = c(align, 0.5), font = if (bold) 2 else 1, col = col, cex = size / 10)
  }
  line = function(x, y, u, v, col = grid, width = 0.55, style = 1) {
    segments(x, y, u, v, col = col, lwd = width * 4 / 3, lty = style)
  }
  dot = function(x, y, col, radius, fill = col, width = 0.95) {
    points(x, y, pch = 21, cex = radius / 2.78, col = col, bg = fill, lwd = width * 4 / 3)
  }
  tick = function(z) ifelse(z == 0, "0", sub("^-", "−", sprintf("%.2f", z)))

  # Panel a. The ranking includes all 27 items, including small negative estimates.
  label(1, 9, "a", 11, blue, TRUE)
  label(16, 9, "Which items stand out?", 11, ink, TRUE)
  label(1, 25, "Mean increase in held-out log loss", 9.3, grey)
  y = function(z) 160 - 2290 * z
  rank_x = seq(28, 198, length.out = 27L)
  ticks = seq(0, 0.05, 0.01)
  line(23, y(ticks), 203, y(ticks))
  tick_x = max(18, 1 + strwidth(tick(ticks), cex = 0.85))
  label(tick_x, y(ticks), tick(ticks), 8.5, grey, align = 1)
  line(23, y(0), 203, y(0), grey)
  colors = c(blue, blue, ink, rep("#7C8993", 24))
  values = items$mean_pfi
  line(rank_x, y(values), rank_x, y(0), colors, 1.25)
  dot(rank_x, y(values), colors, c(2.65, 2.65, 2.15, rep(1.42, 24)), width = 0.5)
  label(rank_x[1:2] + 7, y(values[1:2]), c("Self-rated health", "Depressiveness"), 9.5, ink, TRUE)
  line(rank_x[3] + 2, y(values[3]) - 2, rank_x[3] + 12, 131, grey, 0.65)
  label(rank_x[3] + 15, 130, "Current finances")
  ranks = c(1, 5, 10, 15, 20, 25)
  label(rank_x[ranks], 172, ranks, 8.6, grey, align = 0.5)
  label(113, 189, "Item rank", align = 0.5)

  # Panel b. Both questions use the same reporting margin on the log-loss scale.
  label(225, 9, "b", 11, blue, TRUE)
  label(240, 9, "Which leads clear the margin?", 11, ink, TRUE)
  label(225, 25, "Paired differences in log-loss units", 9.3, grey)
  x = function(z) 237 + (z + 0.01) * 3590
  ticks = (-1:5) / 100
  rows = c(66, 108, 150)
  for (row in rows) line(x(ticks), row - 9, x(ticks), row + 9, grid, 0.5)
  line(x(0), 39, x(0), 160, grid, 0.65)
  line(x(margin), 39, x(margin), 160, ink, 0.95, "33")
  line(x(-0.01), 160, x(0.05), 160, grey)
  label(x(ticks), 172, tick(ticks), 8.6, grey, align = 0.5)
  label(x(margin) + 7, rows - 16, c("Health − 2 × current finances",
    "Depressiveness − 2 × current finances", "Health − depressiveness"), 9.35)
  colors = c(blue, blue, ink)
  line(x(lower), rows, x(upper), rows, colors, 1.6)
  for (limit in list(lower, upper)) line(x(limit), rows - 3, x(limit), rows + 3, colors, 1.6 * 0.78)
  dot(x(estimate[1:2]), rows[1:2], blue, 2.95)
  dot(x(estimate[3]), rows[3], ink, 2.8, fill = "white", width = 1.4)
  line(271, 189, 286, 189, ink, 0.95, "33")
  label(292, 189, sprintf("Reporting margin (%.4f)", margin))
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
draw_shild(file.path(output_dir, "shild_item_comparisons.pdf"))
