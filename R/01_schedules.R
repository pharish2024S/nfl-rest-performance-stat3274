
# Load packages for NFL schedule data, manipulation, and file output.
library(nflreadr)
library(dplyr)
library(readr)

# Download NFL schedules for the 2015–2025 seasons.
schedules <- load_schedules(2015:2025)

# Keep completed regular-season games with available scores and rest data.
games <- schedules |>
  filter(
    game_type == "REG",
    !is.na(home_score),
    !is.na(away_score),
    !is.na(home_rest),
    !is.na(away_rest)
  ) |>
  mutate(
    # Positive rest differential indicates a home-team rest advantage.
    rest_diff = home_rest - away_rest,

    # Encode home wins as 1 and losses as 0. Ties remain missing.
    home_win = case_when(
      home_score > away_score ~ 1L,
      home_score < away_score ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Calculate the final margin from the home team's perspective.
    score_diff = home_score - away_score
  )

# Remove tied games, which do not have a binary win/loss outcome.
games <- games |>
  filter(!is.na(home_win))

# Save the cleaned schedule data for the modeling pipeline.
write_csv(games, "data/raw/nfl_schedules_clean.csv")

# Review the dataset size, first observations, and rest distribution.
print(dim(games))
print(head(games))
summary(games$rest_diff)
