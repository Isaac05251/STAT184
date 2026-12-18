# STAT 184 Final Project Isaac Culler Student ID: 985288357 
# Question: Across EPL teams in 2023-24, were more shots on target per match associated with earning more league points?

library(dplyr)
library(ggplot2)
library(jsonlite)
library(knitr)

options(width = 78)
theme_set(theme_minimal(base_size = 10))

# Read data
fd_raw <- read.csv("data/football_data_uk_E0_2023_24.csv",
                   stringsAsFactors = FALSE)
of_raw <- fromJSON("data/openfootball_en1_2023_24.json", flatten = TRUE)
of_matches <- of_raw$matches

# Standardize the names
# The two data sets use different team names so give each team one name 
name_map <- c(
  "AFC Bournemouth" = "Bournemouth",
  "Arsenal FC" = "Arsenal",
  "Aston Villa FC" = "Aston Villa",
  "Brentford FC" = "Brentford",
  "Brighton & Hove Albion FC" = "Brighton",
  "Burnley FC" = "Burnley",
  "Chelsea FC" = "Chelsea",
  "Crystal Palace FC" = "Crystal Palace",
  "Everton FC" = "Everton",
  "Fulham FC" = "Fulham",
  "Liverpool FC" = "Liverpool",
  "Luton Town FC" = "Luton Town",
  "Manchester City FC" = "Manchester City",
  "Manchester United FC" = "Manchester United",
  "Newcastle United FC" = "Newcastle United",
  "Nottingham Forest FC" = "Nottingham Forest",
  "Sheffield United FC" = "Sheffield United",
  "Tottenham Hotspur FC" = "Tottenham",
  "West Ham United FC" = "West Ham",
  "Wolverhampton Wanderers FC" = "Wolverhampton Wanderers",
  "Man City" = "Manchester City",
  "Man United" = "Manchester United",
  "Nott'm Forest" = "Nottingham Forest",
  "Wolves" = "Wolverhampton Wanderers",
  "Newcastle" = "Newcastle United",
  "Luton" = "Luton Town"
)
std_name <- function(x) {
  out <- name_map[x]
  ifelse(is.na(out), x, out)
}

fd <- fd_raw |>
  transmute(
    date = as.Date(Date, format = "%d/%m/%Y"),
    home = std_name(HomeTeam),
    away = std_name(AwayTeam),
    home_goals = as.integer(FTHG),
    away_goals = as.integer(FTAG),
    result = FTR,
    home_shots = as.integer(HS),
    away_shots = as.integer(AS),
    home_sot = as.integer(HST),
    away_sot = as.integer(AST)
  )

of <- of_matches |>
  transmute(
    round = round,
    date = as.Date(date),
    home = std_name(team1),
    away = std_name(team2),
    of_home_goals = as.integer(sapply(score.ft, `[`, 1)),
    of_away_goals = as.integer(sapply(score.ft, `[`, 2))
  )

# Data check
fd_missing <- sum(!complete.cases(fd))
of_missing <- sum(!complete.cases(of))
fd_dups <- fd |> count(date, home, away) |> filter(n > 1)
of_dups <- of |> count(date, home, away) |> filter(n > 1)

stopifnot(fd_missing == 0, of_missing == 0,
          nrow(fd_dups) == 0, nrow(of_dups) == 0,
          all(fd$result %in% c("H", "D", "A")))

# Join datasets
unmatched_fd <- anti_join(fd, of, by = c("date", "home", "away"))
unmatched_of <- anti_join(of, fd, by = c("date", "home", "away"))
stopifnot(nrow(unmatched_fd) == 0, nrow(unmatched_of) == 0)

matches <- fd |>
  inner_join(of, by = c("date", "home", "away"),
             relationship = "one-to-one")

stopifnot(nrow(matches) == 380,
          all(matches$home_goals == matches$of_home_goals),
          all(matches$away_goals == matches$of_away_goals))

# Aggregate to team season level
home_side <- matches |>
  transmute(team = home, gf = home_goals, ga = away_goals,
            shots = home_shots, sot = home_sot,
            points = case_when(result == "H" ~ 3L,
                               result == "D" ~ 1L, TRUE ~ 0L),
            win = as.integer(result == "H"),
            draw = as.integer(result == "D"),
            loss = as.integer(result == "A"))
away_side <- matches |>
  transmute(team = away, gf = away_goals, ga = home_goals,
            shots = away_shots, sot = away_sot,
            points = case_when(result == "A" ~ 3L,
                               result == "D" ~ 1L, TRUE ~ 0L),
            win = as.integer(result == "A"),
            draw = as.integer(result == "D"),
            loss = as.integer(result == "H"))

teams <- bind_rows(home_side, away_side) |>
  group_by(team) |>
  summarise(matches = n(), wins = sum(win), draws = sum(draw), losses = sum(loss),
            goals_for = sum(gf), goals_against = sum(ga),
            goal_diff = sum(gf) - sum(ga),
            shots = sum(shots), shots_on_target = sum(sot),
            points = sum(points), .groups = "drop") |>
  mutate(sot_per_match = shots_on_target / matches,
         points_per_match = points / matches)

stopifnot(nrow(teams) == 20, all(teams$matches == 38),
          sum(teams$wins) == sum(teams$losses),
          sum(teams$goals_for) == sum(teams$goals_against))

# Audit
audit <- data.frame(
  Check = c("Matches in Football-Data / OpenFootball",
            "Missing selected values (FD / OF)",
            "Duplicate match keys (FD / OF)",
            "Unmatched matches after join (FD / OF)",
            "Matches after join; score agreement",
            "Teams after aggregation (38 matches each)",
            "League-wide wins / losses / draws"),
  Result = c("380 / 380", paste(fd_missing, "/", of_missing),
             paste(nrow(fd_dups), "/", nrow(of_dups)),
             paste(nrow(unmatched_fd), "/", nrow(unmatched_of)),
             paste0(nrow(matches), "; ", sum(matches$home_goals == matches$of_home_goals &
                      matches$away_goals == matches$of_away_goals), " agree"),
             paste0(nrow(teams), " (", sum(teams$matches == 38), " with 38)"),
             paste(sum(teams$wins), "/", sum(teams$losses), "/", sum(teams$draws)))
)
print(audit)

# Summary
summary_table <- data.frame(
  Variable = c("Shots on target per match", "Points per match"),
  Minimum = c(min(teams$sot_per_match), min(teams$points_per_match)),
  Median = c(median(teams$sot_per_match), median(teams$points_per_match)),
  Mean = c(mean(teams$sot_per_match), mean(teams$points_per_match)),
  Maximum = c(max(teams$sot_per_match), max(teams$points_per_match))
)
print(summary_table)

# Linear model
fit <- lm(points_per_match ~ sot_per_match, data = teams)
teams <- teams |> mutate(fitted_points = fitted(fit), residual = residuals(fit))
slope <- unname(coef(fit)[2])
intercept <- unname(coef(fit)[1])
r2 <- summary(fit)$r.squared
rmse <- sqrt(mean(residuals(fit)^2))
pear <- cor(teams$sot_per_match, teams$points_per_match)

model_metrics <- data.frame(
  Measure = c("Teams (n)", "Intercept", "Slope (per 1 SOT/match)",
              "Pearson correlation", "R-squared", "RMSE (points/match)"),
  Value = c(nrow(teams), intercept, slope, pear, r2, rmse)
)
print(model_metrics)

# Largest residuals
largest_residuals <- teams |>
  arrange(desc(abs(residual))) |>
  slice_head(n = 3) |>
  transmute(Team = team, `SOT/match` = sot_per_match, `Pts/match` = points_per_match,
            Fitted = fitted_points, Residual = residual)
print(largest_residuals)

# Plots
label_teams <- teams |>
  filter(team %in% c("Manchester City", "Arsenal", "Sheffield United", "Liverpool")) |>
  mutate(vjust_lab = ifelse(team == "Sheffield United", 1.6, -0.9))

p_scatter <- ggplot(teams, aes(sot_per_match, points_per_match)) +
  geom_point(colour = "#287C8E", size = 2.2, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#C77032", linewidth = 0.8) +
  geom_text(data = label_teams, aes(label = team, vjust = vjust_lab),
            size = 2.6, show.legend = FALSE) +
  scale_y_continuous(expand = expansion(mult = c(0.10, 0.18))) +
  scale_x_continuous(expand = expansion(mult = c(0.08, 0.08))) +
  labs(x = "Shots on target per match", y = "Points per match") +
  theme(panel.grid.minor = element_blank())
print(p_scatter)

p_residual <- ggplot(teams, aes(fitted_points, residual)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
  geom_point(colour = "#287C8E", size = 2, alpha = 0.85) +
  scale_y_continuous(expand = expansion(mult = c(0.12, 0.12))) +
  labs(x = "Fitted points per match", y = "Residual") +
  theme(panel.grid.minor = element_blank())
print(p_residual)
