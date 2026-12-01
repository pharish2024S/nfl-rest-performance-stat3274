
# Load packages used to obtain and summarize NFL play-by-play data.
library(nflreadr)
library(dplyr)
library(readr)

# Define the seasons included in the analysis.
seasons <- 2015:2025

# Store season-level EPA summaries before combining them.
epa_list <- list()

# Process each season separately to reduce memory usage.
for (yr in seasons) {

  cat("Processing season:", yr, "\n")

  # Download play-by-play records for the current season.
  pbp <- load_pbp(yr)

  # Restrict the data to regular-season offensive runs and passes.
  season_epa <- pbp |>
    filter(
      season_type == "REG",
      !is.na(epa),
      !is.na(posteam),
      !is.na(game_id),
      play_type %in% c("run", "pass")
    ) |>
    group_by(game_id, posteam) |>
    summarise(
      # Mean EPA represents offensive efficiency per qualifying play.
      offensive_epa_per_play = mean(epa),

      # Preserve play counts for weighted historical EPA calculations.
      offensive_plays = n(),
      .groups = "drop"
    ) |>
    mutate(season = yr)

  # Store the summarized team-game records by season.
  epa_list[[as.character(yr)]] <- season_epa

  # Release temporary objects before processing the next season.
  rm(pbp, season_epa)
  gc(verbose = FALSE)
}

# Combine all seasons into one team-game EPA dataset.
game_epa_all <- bind_rows(epa_list)

# Export the EPA data for feature engineering and modeling.
write_csv(
  game_epa_all,
  "data/raw/nfl_game_epa_2015_2025.csv"
)

# Check the size and seasonal coverage of the resulting dataset.
cat("\nDataset dimensions:\n")
print(dim(game_epa_all))

cat("\nGames by season:\n")
print(
  game_epa_all |>
    group_by(season) |>
    summarise(
      games = n_distinct(game_id),
      team_observations = n(),
      .groups = "drop"
    )
)

# Verify that qualifying team-game records have valid EPA values.
cat("\nMissing EPA values:\n")
print(sum(is.na(game_epa_all$offensive_epa_per_play)))

# Each game should contain no more than one record per offense.
cat("\nDuplicate team-game observations:\n")
print(
  game_epa_all |>
    count(game_id, posteam) |>
    filter(n > 1)
)
