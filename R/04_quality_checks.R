
# Load packages for validation and data inspection.
library(dplyr)
library(readr)

# Import the cleaned game-level modeling dataset.
data <- read_csv(
  "data/processed/model_ready_games.csv",
  show_col_types = FALSE
)

# Examine the final sample size and seasonal coverage.
cat("\nDataset dimensions:\n")
print(dim(data))

cat("\nGames by season:\n")
print(data |> count(season))

# Check for missing observations and duplicate game identifiers.
cat("\nMissing values:\n")
print(colSums(is.na(data)))

cat("\nDuplicate game IDs:\n")
print(sum(duplicated(data$game_id)))

# Review the distributions of key predictors and outcomes.
cat("\nRest differential summary:\n")
print(summary(data$rest_diff))

cat("\nPregame EPA difference summary:\n")
print(summary(data$pregame_epa_diff))

cat("\nEPA change difference summary:\n")
print(summary(data$epa_change_diff))

# Calculate the overall proportion of games won by the home team.
cat("\nHome win rate:\n")
print(mean(data$home_win))

# Confirm that rest differential agrees with the original rest values.
cat("\nRest differential consistency:\n")
print(all(data$rest_diff == data$home_rest - data$away_rest))

# Verify that the binary home-win outcome matches the final scores.
cat("\nWin outcome consistency:\n")
print(all(
  data$home_win ==
    as.integer(data$home_score > data$away_score)
))

# Count non-finite EPA values that would cause modeling problems.
cat("\nUnexpected infinite values:\n")
print(sum(
  !is.finite(data$pregame_epa_diff) |
    !is.finite(data$epa_change_diff)
))

# Stop execution if any required data-quality condition fails.
stopifnot(
  nrow(data) > 0,
  !anyNA(data),
  !anyDuplicated(data$game_id),
  all(data$home_win %in% c(0, 1)),
  all(data$rest_diff == data$home_rest - data$away_rest),
  all(data$home_win ==
        as.integer(data$home_score > data$away_score)),
  all(is.finite(data$pregame_epa_diff)),
  all(is.finite(data$epa_change_diff))
)

cat("\nAll quality checks passed.\n")
