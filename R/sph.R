
library(dplyr)
library(ggplot2)
library(readr)
library(tidyr)
library(lmtest)
library(sandwich)

# 1. LOAD DATA


nfl <- read_csv(
  "data/processed/model_ready_games_improved.csv",
  show_col_types = FALSE
)

epa <- read_csv(
  "data/raw/nfl_game_epa_2015_2025.csv",
  show_col_types = FALSE
)


# 2. BUILD TEAM-LEVEL DATA


team_data <- bind_rows(
  nfl %>%
    transmute(
      game_id,
      season,
      team = home_team,
      rest_days = home_rest,
      rest_advantage = rest_diff,
      is_home = 1,
      offense = home_game_epa,
      prior_offense = home_prior_epa,
      prior_defense = home_def_epa,
      opponent_offense = away_prior_epa,
      opponent_defense = away_def_epa
    ),
  
  nfl %>%
    transmute(
      game_id,
      season,
      team = away_team,
      rest_days = away_rest,
      rest_advantage = -rest_diff,
      is_home = 0,
      offense = away_game_epa,
      prior_offense = away_prior_epa,
      prior_defense = away_def_epa,
      opponent_offense = home_prior_epa,
      opponent_defense = home_def_epa
    )
) %>%
  mutate(
    team = recode(
      team,
      "OAK" = "LV",
      "SD" = "LAC",
      "STL" = "LA"
    )
  ) %>%
  left_join(
    epa %>%
      select(game_id, posteam, defensive_epa_allowed),
    by = c("game_id", "team" = "posteam")
  ) %>%
  mutate(
    short_rest = as.integer(rest_days <= 4),
    extended_rest = as.integer(rest_days >= 9),
    
    rest_group = factor(
      case_when(
        rest_days <= 4 ~ "Short",
        rest_days >= 9 ~ "Extended",
        TRUE ~ "Normal"
      ),
      levels = c("Normal", "Short", "Extended")
    )
  )

stopifnot(nrow(team_data) == 2 * nrow(nfl))
stopifnot(!anyNA(team_data$defensive_epa_allowed))

cat("\nTOTAL TEAM-GAME OBSERVATIONS:",
    nrow(team_data), "\n")

cat("TOTAL GAMES:",
    n_distinct(team_data$game_id), "\n")


# 3. DESCRIPTIVE STATISTICS


rest_summary <- team_data %>%
  group_by(rest_group) %>%
  summarise(
    N = n(),
    Mean_Offense = mean(offense),
    Mean_Defense = mean(defensive_epa_allowed),
    SD_Offense = sd(offense),
    SD_Defense = sd(defensive_epa_allowed),
    .groups = "drop"
  )

cat("\nOVERALL REST SUMMARY:\n")
print(rest_summary)

# 4. FULL DATA REGRESSIONS (2015-2025)


# Offensive EPA
off_full <- lm(
  offense ~ rest_group + rest_advantage +
    prior_offense + opponent_defense +
    is_home + factor(season),
  data = team_data
)

# Defensive EPA allowed
def_full <- lm(
  defensive_epa_allowed ~
    rest_group + rest_advantage +
    prior_defense + opponent_offense +
    is_home + factor(season),
  data = team_data
)

cat("\nOFFENSIVE FULL MODEL:\n")
print(summary(off_full))

cat("\nDEFENSIVE FULL MODEL:\n")
print(summary(def_full))

# ==========================================
# 5. CLUSTERED STANDARD ERRORS
# ==========================================

cluster_results <- function(model, data) {
  
  ids <- data$game_id[
    as.integer(rownames(model.frame(model)))
  ]
  
  lmtest::coeftest(
    model,
    vcov. = sandwich::vcovCL(
      model,
      cluster = ids
    )
  )
}

cat("\nOFFENSE - CLUSTERED:\n")
print(cluster_results(off_full, team_data))

cat("\nDEFENSE - CLUSTERED:\n")
print(cluster_results(def_full, team_data))


# 6. DOES REST IMPROVE THE MODEL?


off_baseline <- lm(
  offense ~ prior_offense +
    opponent_defense + is_home +
    factor(season),
  data = team_data
)

def_baseline <- lm(
  defensive_epa_allowed ~
    prior_defense + opponent_offense +
    is_home + factor(season),
  data = team_data
)

cat("\nOFFENSE MODEL COMPARISON:\n")
print(anova(off_baseline, off_full))

cat("\nDEFENSE MODEL COMPARISON:\n")
print(anova(def_baseline, def_full))

cat("\nOFFENSE R-SQUARED:\n")
print(c(
  Baseline = summary(off_baseline)$r.squared,
  With_Rest = summary(off_full)$r.squared
))

cat("\nDEFENSE R-SQUARED:\n")
print(c(
  Baseline = summary(def_baseline)$r.squared,
  With_Rest = summary(def_full)$r.squared
))

# ==========================================
# 7. YEAR-BY-YEAR COMPARISON
# ==========================================

yearly_summary <- team_data %>%
  group_by(season, rest_group) %>%
  summarise(
    N = n(),
    Offensive_EPA = mean(offense),
    Defensive_EPA = mean(defensive_epa_allowed),
    .groups = "drop"
  )

cat("\nYEARLY SUMMARY:\n")
print(yearly_summary, n = Inf)

# ==========================================
# 8. HELD-OUT VALIDATION
# ==========================================

train <- filter(team_data, season <= 2023)
val <- filter(team_data, season == 2024)
test <- filter(team_data, season == 2025)

# Do not include factor(season) here:
# 2024 and 2025 are unseen factor levels.

off_train <- lm(
  offense ~ rest_group + rest_advantage +
    prior_offense + opponent_defense + is_home,
  data = train
)

def_train <- lm(
  defensive_epa_allowed ~
    rest_group + rest_advantage +
    prior_defense + opponent_offense + is_home,
  data = train
)

off_train_base <- lm(
  offense ~ prior_offense +
    opponent_defense + is_home,
  data = train
)

def_train_base <- lm(
  defensive_epa_allowed ~
    prior_defense + opponent_offense + is_home,
  data = train
)

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

for (d in list(val, test)) {
  
  year <- unique(d$season)
  
  cat("\nYEAR:", year, "\n")
  
  cat("Offense baseline RMSE:",
      rmse(d$offense,
           predict(off_train_base, newdata = d)),
      "\n")
  
  cat("Offense rest RMSE:",
      rmse(d$offense,
           predict(off_train, newdata = d)),
      "\n")
  
  cat("Defense baseline RMSE:",
      rmse(d$defensive_epa_allowed,
           predict(def_train_base, newdata = d)),
      "\n")
  
  cat("Defense rest RMSE:",
      rmse(d$defensive_epa_allowed,
           predict(def_train, newdata = d)),
      "\n")
}

# ==========================================
# 9. GRAPHS
# ==========================================

# Graph 1: Offensive EPA by rest category
g1 <- ggplot(
  team_data,
  aes(rest_group, offense, fill = rest_group)
) +
  geom_boxplot(alpha = 0.7) +
  labs(
    title = "Offensive EPA by Rest Category (2015-2025)",
    x = "Rest Category",
    y = "Offensive EPA per Play"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(g1)

# Graph 2: Defensive EPA by rest category
g2 <- ggplot(
  team_data,
  aes(rest_group, defensive_epa_allowed,
      fill = rest_group)
) +
  geom_boxplot(alpha = 0.7) +
  labs(
    title = "Defensive EPA Allowed by Rest Category",
    x = "Rest Category",
    y = "Defensive EPA Allowed per Play"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(g2)

# Graph 3: Defensive EPA across seasons
g3 <- ggplot(
  yearly_summary,
  aes(season, Defensive_EPA,
      color = rest_group, group = rest_group)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Defensive EPA by Rest Category Across Seasons",
    x = "Season",
    y = "Mean Defensive EPA Allowed",
    color = "Rest Category"
  ) +
  theme_minimal()

print(g3)

# Graph 4: Offensive EPA across seasons
g4 <- ggplot(
  yearly_summary,
  aes(season, Offensive_EPA,
      color = rest_group, group = rest_group)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Offensive EPA by Rest Category Across Seasons",
    x = "Season",
    y = "Mean Offensive EPA per Play",
    color = "Rest Category"
  ) +
  theme_minimal()

print(g4)

# Graph 5: Rest advantage and defensive EPA
g5 <- ggplot(
  team_data,
  aes(rest_advantage, defensive_epa_allowed)
) +
  geom_jitter(alpha = 0.12, width = 0.15) +
  geom_smooth(method = "lm", color = "blue") +
  labs(
    title = "Relative Rest Advantage vs Defensive EPA",
    x = "Rest Advantage (Days)",
    y = "Defensive EPA Allowed per Play"
  ) +
  theme_minimal()

print(g5)

# Graph 6: Rest advantage and offensive EPA
g6 <- ggplot(
  team_data,
  aes(rest_advantage, offense)
) +
  geom_jitter(alpha = 0.12, width = 0.15) +
  geom_smooth(method = "lm", color = "red") +
  labs(
    title = "Relative Rest Advantage vs Offensive EPA",
    x = "Rest Advantage (Days)",
    y = "Offensive EPA per Play"
  ) +
  theme_minimal()

print(g6)

# 10. SAVE GRAPHS


dir.create("results", showWarnings = FALSE)

plots <- list(g1, g2, g3, g4, g5, g6)

for (i in seq_along(plots)) {
  ggsave(
    paste0("results/rest_linear_", i, ".png"),
    plots[[i]],
    width = 9,
    height = 5,
    dpi = 300
  )
}
install.packages(c(
  "nflreadr", "dplyr", "tidyr", "readr",
  "ggplot2", "geosphere", "tidygeocoder",
  "lutz", "lubridate", "sandwich", "lmtest"
))
