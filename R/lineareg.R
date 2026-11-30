# Load required packages
library(dplyr)
library(ggplot2)
library(readr)
library(tidyr)
library(lmtest)
library(sandwich)

# 1. Load data

# Check that the improved model dataset exists
input_path <- "R/model_ready_games_improved.csv"

if (!file.exists(input_path)) {
  stop("Missing ", input_path, ". Check the R folder.")
}

nfl <- read_csv(input_path, show_col_types = FALSE)

# Load NFL game EPA data
epa_path <- "R/nfl_game_epa_2015_2025.csv"

if (!file.exists(epa_path)) {
  stop("Missing ", epa_path, ". Check the R folder.")
}

epa <- read_csv(epa_path, show_col_types = FALSE)

# Create a folder for reports
dir.create("reports", showWarnings = FALSE)


# 2. Build team-level data

# Create two observations per game, one for each team
team_data <- bind_rows(
  
  # Home team observations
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
  
  # Away team observations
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
  
  # Match historical team abbreviations between datasets
  mutate(
    team = recode(
      team,
      "OAK" = "LV",
      "SD" = "LAC",
      "STL" = "LA"
    )
  ) %>%
  
  # Join defensive EPA allowed for each team and game
  left_join(
    epa %>%
      select(game_id, posteam, defensive_epa_allowed),
    by = c("game_id", "team" = "posteam")
  ) %>%
  
  # Divide rest days into short, normal, and extended rest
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

# Check that each game has two observations
stopifnot(nrow(team_data) == 2 * nrow(nfl))

# Check for missing defensive EPA values after the join
stopifnot(!anyNA(team_data$defensive_epa_allowed))

# Display the final sample size
cat("\nTOTAL TEAM-GAME OBSERVATIONS:",
    nrow(team_data), "\n")

cat("TOTAL GAMES:",
    n_distinct(team_data$game_id), "\n")


# 3. Descriptive statistics

# Compare average offensive and defensive performance by rest category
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


# 4. Full data regressions (2015-2025)

# Model offensive EPA using rest, team strength, and control variables
off_full <- lm(
  offense ~ rest_group + rest_advantage +
    prior_offense + opponent_defense +
    is_home + factor(season),
  data = team_data
)

# Model defensive EPA allowed using the corresponding strength variables
def_full <- lm(
  defensive_epa_allowed ~
    rest_group + rest_advantage +
    prior_defense + opponent_offense +
    is_home + factor(season),
  data = team_data
)

# Season effects account for differences across NFL seasons

# Display regression summaries
cat("\nOFFENSIVE FULL MODEL:\n")
print(summary(off_full))

cat("\nDEFENSIVE FULL MODEL:\n")
print(summary(def_full))


# 5. Clustered standard errors

# Cluster by game since both teams in a game are related observations
cluster_results <- function(model, data) {
  
  # Match game IDs to the observations used in the model
  ids <- data$game_id[
    as.integer(rownames(model.frame(model)))
  ]
  
  # Calculate coefficients with game-clustered standard errors
  lmtest::coeftest(
    model,
    vcov. = sandwich::vcovCL(
      model,
      cluster = ids
    )
  )
}

# Display adjusted standard errors and p-values
cat("\nOFFENSE - CLUSTERED:\n")
print(cluster_results(off_full, team_data))

cat("\nDEFENSE - CLUSTERED:\n")
print(cluster_results(def_full, team_data))


# 6. Does rest improve the model?

# Offensive baseline model without rest variables
off_baseline <- lm(
  offense ~ prior_offense +
    opponent_defense + is_home +
    factor(season),
  data = team_data
)

# Defensive baseline model without rest variables
def_baseline <- lm(
  defensive_epa_allowed ~
    prior_defense + opponent_offense +
    is_home + factor(season),
  data = team_data
)

# Use conventional F-tests to compare the nested models
cat("\nOFFENSE MODEL COMPARISON:\n")
print(anova(off_baseline, off_full))

cat("\nDEFENSE MODEL COMPARISON:\n")
print(anova(def_baseline, def_full))

# Compare explained variation with and without rest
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


# 7. Year-by-year comparison

# Calculate average EPA by season and rest category
yearly_summary <- team_data %>%
  group_by(season, rest_group) %>%
  summarise(
    N = n(),
    Offensive_EPA = mean(offense),
    Defensive_EPA = mean(defensive_epa_allowed),
    .groups = "drop"
  )

# Display all seasons to compare performance over time
cat("\nYEARLY SUMMARY:\n")
print(yearly_summary, n = Inf)


# 8. Held-out validation

# Split the data chronologically to evaluate future predictions
train <- filter(team_data, season <= 2023)
val <- filter(team_data, season == 2024)
test <- filter(team_data, season == 2025)

# Season factors are excluded because 2024 and 2025 are unseen levels

# Train the offensive model with rest variables
off_train <- lm(
  offense ~ rest_group + rest_advantage +
    prior_offense + opponent_defense + is_home,
  data = train
)

# Train the defensive model with rest variables
def_train <- lm(
  defensive_epa_allowed ~
    rest_group + rest_advantage +
    prior_defense + opponent_offense + is_home,
  data = train
)

# Train the offensive baseline model
off_train_base <- lm(
  offense ~ prior_offense +
    opponent_defense + is_home,
  data = train
)

# Train the defensive baseline model
def_train_base <- lm(
  defensive_epa_allowed ~
    prior_defense + opponent_offense + is_home,
  data = train
)

# Calculate root mean squared prediction error
rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

# Compare prediction accuracy on the validation and test sets
for (d in list(val, test)) {
  
  year <- unique(d$season)
  
  cat("\nYEAR:", year, "\n")
  
  # Offensive predictions without rest
  cat("Offense baseline RMSE:",
      rmse(d$offense,
           predict(off_train_base, newdata = d)),
      "\n")
  
  # Offensive predictions with rest
  cat("Offense rest RMSE:",
      rmse(d$offense,
           predict(off_train, newdata = d)),
      "\n")
  
  # Defensive predictions without rest
  cat("Defense baseline RMSE:",
      rmse(d$defensive_epa_allowed,
           predict(def_train_base, newdata = d)),
      "\n")
  
  # Defensive predictions with rest
  cat("Defense rest RMSE:",
      rmse(d$defensive_epa_allowed,
           predict(def_train, newdata = d)),
      "\n")
}


# 9. Graphs

# Graph 1: Compare offensive EPA distributions across rest categories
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


# Graph 2: Compare defensive EPA distributions across rest categories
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


# Graph 3: Examine defensive performance across seasons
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


# Graph 4: Examine offensive performance across seasons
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


# Graph 5: Relationship between relative rest and defensive performance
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


# Graph 6: Relationship between relative rest and offensive performance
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


# 10. Save graphs

# Create a folder for the exported figures
dir.create("results", showWarnings = FALSE)

# Store all six graphs in a list
plots <- list(g1, g2, g3, g4, g5, g6)

# Save each graph as a high-resolution PNG
for (i in seq_along(plots)) {
  ggsave(
    paste0("results/rest_linear_", i, ".png"),
    plots[[i]],
    width = 9,
    height = 5,
    dpi = 300
  )
}


# Install project packages if needed
install.packages(c(
  "nflreadr", "dplyr", "tidyr", "readr",
  "ggplot2", "geosphere", "tidygeocoder",
  "lutz", "lubridate", "sandwich", "lmtest"
))


# 11. Offensive EPA regression table

# Load packages for formatting regression tables
library(knitr)
library(kableExtra)

# Store offensive regression coefficients and clustered p-values
offense_results <- data.frame(
  Variable = c(
    "Short Rest",
    "Extended Rest",
    "Rest Advantage",
    "Prior Offensive Strength",
    "Opponent Defensive Strength",
    "Home Field"
  ),
  Coefficient = c(
    0.00611, -0.02114, 0.00321,
    0.57935, -0.39718, -0.00356
  ),
  `p-value` = c(
    0.60963, 0.04331, 0.01436,
    0.00001, 0.00001, 0.51549
  ),
  check.names = FALSE
)

# Round coefficients to four decimal places and display their signs
offense_results$Coefficient <- sprintf(
  "%+.4f",
  offense_results$Coefficient
)

# Format small p-values for readability
offense_results$`p-value` <- ifelse(
  offense_results$`p-value` < 0.001,
  "<0.001",
  sprintf("%.4f", offense_results$`p-value`)
)

# Create a formatted table highlighting significant variables
kable(
  offense_results,
  format = "html",
  escape = FALSE,
  caption = "Offensive EPA Linear Regression Results",
  align = c("l", "c", "c")
) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover"),
    full_width = FALSE,
    position = "center",
    font_size = 15
  ) %>%
  row_spec(
    c(2, 3, 4, 5),
    bold = TRUE,
    background = "#E8F1FA"
  ) %>%
  footnote(
    general = "R² = 0.1128 | Significant at p < 0.05 | Game-clustered standard errors. Season coefficients omitted.",
    general_title = ""
  )


# 12. Offensive EPA presentation table

library(knitr)
library(kableExtra)

# Store offensive regression results for the presentation
offense_table <- data.frame(
  Variable = c(
    "Short Rest",
    "Extended Rest",
    "Rest Advantage",
    "Prior Offensive Strength",
    "Opponent Defensive Strength",
    "Home Field"
  ),
  Coefficient = c(
    0.00611, -0.02114, 0.00321,
    0.57935, -0.39718, -0.00356
  ),
  `p-value` = c(
    "0.6096", "0.0433", "0.0144",
    "<0.001", "<0.001", "0.5155"
  ),
  check.names = FALSE
)

# Format coefficients to four decimal places
offense_table$Coefficient <- sprintf(
  "%+.4f", offense_table$Coefficient
)

# Create a plain black-and-white table for the slides
kable(
  offense_table,
  format = "html",
  caption = "Offensive EPA Regression Results",
  align = c("l", "c", "c"),
  escape = FALSE
) %>%
  kable_styling(
    bootstrap_options = "none",
    full_width = FALSE,
    position = "center",
    font_size = 16
  ) %>%
  row_spec(0, bold = TRUE) %>%
  footnote(
    general = "R² = 0.1128. Season effects included. Game-clustered standard errors.",
    general_title = ""
  )


# 13. Defensive EPA presentation table

library(knitr)
library(kableExtra)

# Store defensive regression coefficients and clustered p-values
defense_table <- data.frame(
  Variable = c(
    "Short Rest",
    "Extended Rest",
    "Rest Advantage",
    "Prior Defensive Strength",
    "Opponent Offensive Strength",
    "Home Field"
  ),
  Coefficient = c(
    0.00603, -0.02243, 0.00045,
    -0.39613, 0.57840, 0.00318
  ),
  `p-value` = c(
    "0.6140", "0.0317", "0.7280",
    "<0.001", "<0.001", "0.5616"
  ),
  check.names = FALSE
)

# Use the same coefficient formatting as the offensive table
defense_table$Coefficient <- sprintf(
  "%+.4f", defense_table$Coefficient
)

# Create the defensive regression table for the slides
kable(
  defense_table,
  format = "html",
  caption = "Defensive EPA Allowed Model",
  align = c("l", "c", "c"),
  escape = FALSE
) %>%
  kable_styling(
    bootstrap_options = "none",
    full_width = FALSE,
    position = "center",
    font_size = 16
  ) %>%
  row_spec(0, bold = TRUE) %>%
  footnote(
    general = "R² = 0.1129. Season effects included. Game-clustered standard errors.",
    general_title = ""
  )
