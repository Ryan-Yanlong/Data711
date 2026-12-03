cross_section <- read.csv("data/analysis/crude_2023.csv")
panel <- read.csv("data/analysis/age_adjusted_2019_2023.csv")
stopifnot(!anyDuplicated(cross_section$state),
          !anyDuplicated(panel[c("state", "year")]))
panel$year <- factor(panel$year)

# Bivariate OLS and Pearson correlation for the 2023 crude estimates.
bivariate <- lm(diabetes ~ inactivity, data = cross_section)
pearson <- cor.test(cross_section$inactivity, cross_section$diabetes)
scatter_stats <- data.frame(n = nrow(cross_section),
                            pearson_r = unname(pearson$estimate),
                            pearson_p = pearson$p.value,
                            intercept = unname(coef(bivariate)[1]),
                            slope = unname(coef(bivariate)[2]))
write.csv(scatter_stats, "results/scatter_statistics.csv", row.names = FALSE)

formulas <- list(
  "Year only" = diabetes ~ year,
  "Year + smoking + obesity" = diabetes ~ year + smoking + obesity,
  "Full model (+ inactivity)" = diabetes ~ year + smoking + obesity + inactivity
)
fits <- lapply(formulas, lm, data = panel)

# Keep all years from the held-out state outside each training fold.
held_out <- function(formula) {
  prediction <- rep(NA_real_, nrow(panel))
  for (state in unique(panel$state)) {
    test <- panel$state == state
    fit <- lm(formula, data = panel[!test, ])
    prediction[test] <- predict(fit, newdata = panel[test, ])
  }
  stopifnot(all(is.finite(prediction)))
  prediction
}

predictions <- lapply(formulas, held_out)
total_ss <- sum((panel$diabetes - mean(panel$diabetes))^2)
metrics <- do.call(rbind, lapply(names(formulas), function(model) {
  squared_error <- (panel$diabetes - predictions[[model]])^2
  data.frame(model = model, n = nrow(panel),
             in_sample_r2 = summary(fits[[model]])$r.squared,
             cv_r2 = 1 - sum(squared_error) / total_ss,
             rmse_pp = sqrt(mean(squared_error)))
}))
write.csv(metrics, "results/model_metrics.csv", row.names = FALSE)

held_out_table <- do.call(rbind, lapply(names(formulas), function(model) {
  data.frame(model = model, state = panel$state, year = panel$year,
             observed = panel$diabetes, predicted = predictions[[model]])
}))
write.csv(held_out_table, "results/held_out_predictions.csv", row.names = FALSE)

full_fit <- fits[[3]]
full_r2 <- summary(full_fit)$r.squared
contributions <- do.call(rbind, lapply(c("smoking", "obesity", "inactivity"), function(term) {
  reduced <- update(formula(full_fit), paste(". ~ . -", term))
  reduced_r2 <- summary(lm(reduced, data = panel))$r.squared
  slope <- unname(coef(full_fit)[term])
  data.frame(factor = term, coefficient = slope,
             std_beta = slope * sd(panel[[term]]) / sd(panel$diabetes),
             delta_r2 = full_r2 - reduced_r2)
}))
write.csv(contributions, "results/variable_contributions.csv", row.names = FALSE)
