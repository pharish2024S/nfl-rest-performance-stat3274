
# Load packages for schedule retrieval and audit comparisons.
library(nflreadr)
library(dplyr)
library(readr)

# Retrieve completed regular-season games from 2015–2025.
schedules <- load_schedules(2015:2025) |>
  filter(
    game_type == "REG",
    !is.na(home_score),
    !is.na(away_score),
    !is.na(home_rest),
    !is.na(away_rest)
  )

# Load the final dataset produced by the feature engineering pipeline.
data <- read_csv(
  "data/processed/model_ready_games.csv",
  show_col_types = FALSE
)

# Identify source games excluded from the model-ready sample.
excluded <- schedules |>
  anti_join(
    data |> select(game_id),
    by = "game_id"
  )

# Compare the original schedule count with the final modeling count.
cat("\nOriginal games:\n")
print(nrow(schedules))

cat("\nModeling games:\n")
print(nrow(data))

cat("\nExcluded games:\n")
print(nrow(excluded))

# Investigate whether exclusions are concentrated in particular weeks.
cat("\nExcluded games by week:\n")
print(excluded |> count(week))

# Review excluded games across seasons for potential coverage problems.
cat("\nExcluded games by season:\n")
print(excluded |> count(season))

# Identify tied games that cannot be assigned a binary win outcome.
cat("\nExcluded tied games:\n")
print(
  excluded |>
    filter(home_score == away_score) |>
    select(game_id, season, week)
)

# Confirm historical EPA features are based on earlier offensive plays.
cat("\nPregame EPA availability:\n")
print(
  data |>
    summarise(
      min_home_prior_plays = min(home_prior_plays),
      min_away_prior_plays = min(away_prior_plays),
      missing_pregame_epa =
        sum(is.na(pregame_epa_diff))
    )
)

# Check sample accounting, uniqueness, historical data, and season range.
cat("\nModeling dataset checks:\n")
stopifnot(
  # Every original game must be retained or identified as excluded.
  nrow(data) + nrow(excluded) == nrow(schedules),

  # Each included NFL game must appear exactly once.
  !anyDuplicated(data$game_id),

  # Both teams require previous offensive plays for pregame EPA.
  all(data$home_prior_plays > 0),
  all(data$away_prior_plays > 0),

  # Historical strength must be available for every retained game.
  !anyNA(data$pregame_epa_diff),

  # Keep only the intended 2015–2025 seasons.
  all(data$season >= 2015 & data$season <= 2025)
)

cat("\nAudit checks passed.\n")
