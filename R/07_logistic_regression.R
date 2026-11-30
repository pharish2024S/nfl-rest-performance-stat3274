# 07_logistic_regression.R
# This script checks whether rest differential helps predict if the home team wins.
# Run it from the project root after scripts 01, 02 and 03 have built the data file.
# It saves two small result tables in the reports folder.

library(dplyr)
library(readr)

# 1. Load the data
# Each row is one NFL game from the home team's point of view, and ties are already removed.
input_path <- "data/processed/model_ready_games.csv"
if (!file.exists(input_path)) {
  stop("Missing ", input_path, ". Run R/01_schedules.R, R/02_pbp_epa.R and R/03_build_features.R first.")
}
dir.create("reports", showWarnings = FALSE)

# Keep only the games that have every value the models need
games <- read_csv(input_path, show_col_types = FALSE) |>
  filter(!is.na(home_win), !is.na(rest_diff), !is.na(pregame_epa_diff))

cat("Games:", nrow(games), "\n")
print(table(games$season))

# 2. Fit the two models
# The baseline uses pregame team strength and a season effect.
m0 <- glm(home_win ~ pregame_epa_diff + factor(season), data = games, family = binomial)
# The second model adds rest differential, which is home rest days minus away rest days.
m1 <- glm(home_win ~ rest_diff + pregame_epa_diff + factor(season), data = games, family = binomial)

# 3. Pull out the coefficients
# Odds ratios are the exponent of the coefficients, which makes them easier to read.
# The confidence intervals here are Wald intervals.
coefs <- summary(m1)$coefficients
ci <- confint.default(m1)
tab <- data.frame(
  term = rownames(coefs),
  coef = round(coefs[, 1], 4),
  odds_ratio = round(exp(coefs[, 1]), 3),
  ci_low = round(exp(ci[, 1]), 3),
  ci_high = round(exp(ci[, 2]), 3),
  p_value = round(coefs[, 4], 4)
)
# Hide the season rows when printing so the main results are easy to see
print(tab[!grepl("season", tab$term), ], row.names = FALSE)

# 4. Test whether rest adds anything
# The likelihood ratio test asks if the model with rest fits better than the baseline.
cat("\nLikelihood ratio test (does rest_diff improve the model?)\n")
print(anova(m0, m1, test = "Chisq"))

# McFadden R2 is the logistic version of R2, measured against a model with no predictors.
null <- glm(home_win ~ 1, data = games, family = binomial)
mcf <- function(m) 1 - as.numeric(logLik(m)) / as.numeric(logLik(null))
cat("\nMcFadden R2 without rest:", round(mcf(m0), 4), "\n")
cat("McFadden R2 with rest:   ", round(mcf(m1), 4), "\n")

# 5. Check predictions on seasons the model has not seen
# We train on the earlier seasons and test on later ones, so the future never predicts the past.

# AUC is the chance that a random home win gets a higher predicted probability than a random loss.
auc <- function(y, p) {
  r <- rank(p)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Fit a model on the training games, then score it on new games.
# Probabilities are kept just inside 0 and 1 so the log never breaks.
score <- function(f, tr, te) {
  m <- glm(f, data = tr, family = binomial)
  p <- pmin(pmax(predict(m, te, type = "response"), 1e-6), 1 - 1e-6)
  y <- te$home_win
  c(log_loss = -mean(y * log(p) + (1 - y) * log(1 - p)),
    brier = mean((p - y)^2),
    auc = auc(y, p))
}

# Train on 2015 to 2023, check on 2024, and test on 2025
train <- filter(games, season <= 2023)
valid <- filter(games, season == 2024)
test <- filter(games, season == 2025)

f0 <- home_win ~ pregame_epa_diff
f1 <- home_win ~ pregame_epa_diff + rest_diff

results <- round(rbind(
  validation_without_rest = score(f0, train, valid),
  validation_with_rest = score(f1, train, valid),
  test_without_rest = score(f0, train, test),
  test_with_rest = score(f1, train, test)
), 4)
cat("\nChronological evaluation (train 2015 to 2023)\n")
print(results)

# 6. Save the results so they can be added to the repository
write_csv(tab, "reports/logistic_coefficients.csv")
write_csv(data.frame(model = rownames(results), results), "reports/logistic_evaluation.csv")
