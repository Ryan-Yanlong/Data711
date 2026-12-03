device_type <- if (capabilities("cairo")) "cairo" else getOption("bitmapType")

# Figure 1. 2023 crude estimates and the fitted bivariate line.
x <- cross_section$inactivity
y <- cross_section$diabetes
southern_codes <- c("DE", "DC", "FL", "GA", "MD", "NC", "SC", "VA", "WV",
                    "AL", "KY", "MS", "TN", "AR", "LA", "OK", "TX")
south <- cross_section$state %in% southern_codes
nc <- cross_section$state == "NC"
png("results/inactivity_diabetes_2023.png", 2100, 1510, res = 210, type = device_type)
par(mar = c(4.3, 4.5, 3.6, 1), mgp = c(2.6, .65, 0),
    las = 1, tcl = -.23, fg = "#555555")
plot(x, y, type = "n", axes = FALSE,
     xlab = "Adults reporting no leisure-time physical activity (crude %)",
     ylab = "Crude diabetes prevalence (%)")
abline(v = axTicks(1), h = axTicks(2), col = "#D5D5D5")
axis(1, col = "#BBBBBB")
axis(2, col = "#BBBBBB")
box(col = "#CCCCCC")
abline(bivariate, lty = 2, lwd = 2)
points(x, y, pch = 16, col = ifelse(south, "#F33246", "#969696"), cex = 1.2)
points(x[nc], y[nc], pch = 21, bg = "#0086C0", col = "black", lwd = 1.5, cex = 1.4)
text(x[nc], y[nc] + .19, "North Carolina", pos = 4, offset = .35,
     col = "#007DAF", font = 2, cex = .92)
legend("topleft", inset = .011, legend = c("Other", "South", "North Carolina", "Trend"),
       pch = c(16, 16, 21, NA), pt.bg = c(NA, NA, "#0086C0", NA),
       col = c("#969696", "#F33246", "black", "black"),
       lty = c(NA, NA, NA, 2), lwd = c(NA, NA, 1.5, 2),
       bg = "white", box.col = "#CCCCCC", cex = .9)
title(main = sprintf(paste0("No Leisure-Time Physical Activity and Diabetes by State, 2023",
                            "\nPositive association (r = %.2f)"), scatter_stats$pearson_r),
      cex.main = 1.13)
invisible(dev.off())

# Figure 2. Standardized slopes and the loss of fit after omitting each predictor.
png("results/diabetes_factor_bars.png", 2150, 830, res = 200, type = device_type)
layout(matrix(1:2, 1), widths = c(1.63, 1))
par(mar = c(4, 9.7, 2.9, 1.2), mgp = c(2.25, .6, 0), las = 1)
draw_bars <- function(values, limits, ticks, heading, x_label, labels, colors, show_names) {
  rows <- seq_along(values)
  plot.new()
  plot.window(xlim = limits, ylim = c(.5, 3.5), xaxs = "i", yaxs = "i")
  abline(v = ticks, col = "#E4E8EB", lwd = .7)
  rect(pmin(0, values), rows - .23, pmax(0, values), rows + .23,
       col = colors, border = NA)
  abline(v = 0, col = "#424D56")
  axis(1, at = ticks, tck = -.022, cex.axis = .89, col = "#8B969E")
  if (show_names) {
    axis(2, at = rows, labels = c("Current smoking", "Obesity",
                                 "No leisure-time\nphysical activity"),
         lwd = 0, line = -.3)
  }
  text(values, rows, labels, pos = ifelse(values < 0, 2, 4), offset = .35, cex = .94)
  title(main = heading, xlab = x_label, cex.main = 1.05, font.main = 1)
}
beta <- contributions$std_beta
loss <- 100 * contributions$delta_r2
draw_bars(beta, c(min(-.30, min(beta) - .12), max(.76, max(beta) + .12)),
          seq(-.2, .6, .2), "Adjusted association", "Standardized coefficient (\u03b2)",
          sprintf("%+.2f", beta), ifelse(beta < 0, "#937C94", "#3078A0"), TRUE)
par(mar = c(4, .6, 2.9, 1))
draw_bars(loss, c(0, max(18.3, max(loss) + 3)), c(0, 5, 10, 15),
          "Loss of fit when omitted", "Decrease in R\u00b2 (percentage points)",
          sprintf("%.1f", loss), "#4C8574", FALSE)
invisible(dev.off())

# Figure 3. Out-of-state predictions on common axes across the three models.
png("results/state_diabetes_validation.png", 2400, 930, res = 190, type = device_type)
par(mfrow = c(1, 3), mar = c(4.4, 3.9, 2.6, .8),
    mgp = c(2.45, .72, 0), las = 1, bty = "l")
limits <- range(pretty(range(panel$diabetes, unlist(predictions))))
nc <- panel$state == "NC"
for (j in seq_along(formulas)) {
  predicted <- predictions[[j]]
  plot(panel$diabetes, predicted, type = "n", xlim = limits, ylim = limits,
       xlab = "Observed diabetes prevalence (%)", ylab = "Held-out prediction (%)",
       main = names(formulas)[j], cex.main = 1)
  grid(col = "#E5E5E5")
  abline(0, 1, lty = 2, col = "#343434")
  points(panel$diabetes[!nc], predicted[!nc], pch = 16, cex = .66,
         col = adjustcolor("#737C81", .6))
  points(panel$diabetes[nc], predicted[nc], pch = 21, cex = .93,
         bg = "#1988B9", col = "#123C4D")
  legend("topleft", sprintf("CV R\u00b2 = %.3f\nRMSE = %.2f pp",
                            metrics$cv_r2[j], metrics$rmse_pp[j]), bty = "n", cex = .8)
  if (j == 1) {
    legend("bottomright", c("Other states", "North Carolina", "Perfect prediction"),
           pch = c(16, 21, NA), pt.bg = c(NA, "#1988B9", NA), lty = c(NA, NA, 2),
           col = c("#737C81", "#123C4D", "#343434"), bty = "n", cex = .72)
  }
}
invisible(dev.off())
