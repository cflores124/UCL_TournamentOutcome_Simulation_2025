# Title:   Simulating Champions League Tournament Outcomes with Zero-Inflated Poisson Models
# File:    02_UCL_Tournament_MonteCarlo.R
# Project: UCL_TournamentOutcome_Simulation_2025


# INSTALL AND LOAD PACKAGES ################################

# Install and load required packages using pacman
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(readxl, dplyr, tidyr, MASS, ggplot2, magrittr, pscl, scales, purrr, here)

dir.create(here("visuals"), showWarnings = FALSE)
stopifnot(basename(here()) == "UCL_TournamentOutcome_Simulation_2025")


# LOAD & PREP DATA #########################################

# Read match-level data (goals, xG, ratings, etc.) from Excel
match_data <- read_excel(
  here("data", "01_ucl_match_data.xlsx")
) %>%
  as_tibble()


# MODEL: ZERO-INFLATED POISSON FOR GOALS ###################

# Fit Zero-Inflated Poisson (ZIP) models for home and away goals
home_zip_model <- zeroinfl(home_goals ~ home_xG * away_save_rate, data = match_data, dist = "poisson")
away_zip_model <- zeroinfl(away_goals ~ away_xG * home_save_rate, data = match_data, dist = "poisson")


# DISPERSION CHECK FOR AWAY MODEL ##########################

# Compute observed and predicted away goals from the away ZIP model
observed  <- match_data$away_goals
predicted <- predict(away_zip_model, type = "response")

# Calculate Pearson residuals for the away model
pearson_resid <- (observed - predicted) / sqrt(predicted)

# Degrees of freedom: number of observations minus number of estimated parameters
df <- length(observed) - length(coef(away_zip_model))

# Dispersion ratio: sum of squared Pearson residuals divided by degrees of freedom
dispersion_ratio <- sum(pearson_resid^2) / df

cat("Dispersion ratio:", dispersion_ratio, "\n")


# TEAM-LEVEL AGGREGATION ###################################

# Aggregate team stats by combining home and away rows:
# compute average xG, save rate, and rating per team
team_data <- match_data %>%
  pivot_longer(cols = c(home_team, away_team), names_to = "Location", values_to = "Team") %>%
  mutate(
    xG        = ifelse(Location == "home_team", home_xG, away_xG),
    save_rate = ifelse(Location == "home_team", home_save_rate, away_save_rate),
    Rating    = ifelse(Location == "home_team", current_home_rating, current_away_rating)
  ) %>%
  group_by(Team) %>%
  summarise(
    avg_xG      = mean(xG, na.rm = TRUE),
    avg_save_rate = mean(save_rate, na.rm = TRUE),
    Rating      = mean(Rating, na.rm = TRUE)
  )


# DEFINE ROUND OF 16 MATCHUPS ##############################

# Specify Round of 16 pairings (Team1 vs Team2)
round16_matchups <- data.frame(
  Team1 = c("Paris", "Club Brugge", "Real Madrid", "PSV", "Feyenoord", "Bayern Munich", "B. Dortmund", "Benfica"),
  Team2 = c("Liverpool", "Aston Villa", "Atleti", "Arsenal", "Inter", "Leverkusen", "Lille", "Barcelona")
)

# Sanity check: ensure no missing values in key team-level stats
if (any(is.na(team_data$avg_xG)) | any(is.na(team_data$avg_save_rate)) | any(is.na(team_data$Rating))) {
  stop("Error: `team_data` contains missing values. Please check data processing.")
}


# SINGLE MATCH SIMULATION FUNCTION #########################

# Simulate a single match between two teams, using:
# - ZIP models for expected goals
# - rating-based adjustment factor
# - a simple in-memory cache to reuse predictions
simulate_match <- function(team1, team2, home_model, away_model, data, prediction_cache) {
  # Check if prediction is already in cache
  match_key <- paste(team1, team2, sep = "_")
  if (match_key %in% names(prediction_cache)) {
    return(prediction_cache[[match_key]])
  }
  
  team1_data <- data %>% filter(Team == team1)
  team2_data <- data %>% filter(Team == team2)
  
  if (nrow(team1_data) == 0 | nrow(team2_data) == 0) {
    stop(paste("Error: One or both teams not found in data:", team1, team2))
  }
  
  # Compute rating difference (team1 - team2)
  rating_diff <- team1_data$Rating - team2_data$Rating
  
  # Define an adjustment factor based on rating difference (logistic-like scaling)
  rating_factor <- 1 + (rating_diff * 0.00175)  # Up to ~±17.5% adjustment
  
  # Ensure the adjustment factor remains within a reasonable range
  rating_factor <- max(min(rating_factor, 1.3), 0.7)  # Bounds between 70% and 130%
  
  # Predict home team expected goals using the home ZIP model
  home_pred <- pmax(predict(
    home_model,
    newdata = data.frame(
      home_xG            = team1_data$avg_xG,
      away_save_rate     = team2_data$avg_save_rate,
      current_home_rating = team1_data$Rating
    ),
    type = "response"
  ), 0) * rating_factor  # Adjusted for team rating
  
  # Predict away team expected goals using the away ZIP model
  away_pred <- pmax(predict(
    away_model,
    newdata = data.frame(
      away_xG            = team2_data$avg_xG,
      home_save_rate     = team1_data$avg_save_rate,
      current_away_rating = team2_data$Rating
    ),
    type = "response"
  ), 0) * (1 / rating_factor)  # Inverse adjustment
  
  # Generate an actual simulated scoreline via Poisson draws
  result <- c(rpois(1, lambda = home_pred), rpois(1, lambda = away_pred))
  
  # Store in cache for reuse
  prediction_cache[[match_key]] <- result
  
  return(result)
}


# PENALTY SHOOTOUT LOGIC ###################################

# Simulate penalties if still tied after extra time, with
# rating-based advantage turned into a shootout probability
penalty_shootout <- function(team1, team2, data) {
  team1_data <- data %>% filter(Team == team1)
  team2_data <- data %>% filter(Team == team2)
  
  team1_prob <- 0.5 + (team1_data$Rating - team2_data$Rating) * 0.0015  # Smooth probability shift
  team1_prob <- max(min(team1_prob, 0.75), 0.25)  # Bound between 25%–75%
  
  return(sample(c(team1, team2), 1, prob = c(team1_prob, 1 - team1_prob)))
}


# EXTRA TIME & TIEBREAKERS #################################

# Resolve ties after two legs by simulating:
# - extra time goals, then
# - a penalty shootout if still tied
resolve_tiebreaker <- function(team1, team2, data) {
  et_goals <- sample(0:2, 2, replace = TRUE, prob = c(0.6, 0.3, 0.1))
  if (et_goals[1] != et_goals[2]) {
    return(ifelse(et_goals[1] > et_goals[2], team1, team2))
  }
  return(penalty_shootout(team1, team2, data))  # Use rating-based penalties if ET is tied
}


# TWO-LEG TIE SIMULATION ###################################

# Simulate a two-leg knockout tie:
# first_leg: team1 home vs team2 away
# second_leg: team2 home vs team1 away
# if aggregate is tied, apply tie-breaking logic
simulate_two_leg_tie <- function(team1, team2, home_model, away_model, data, prediction_cache) {
  first_leg  <- simulate_match(team1, team2, home_model, away_model, data, prediction_cache)
  second_leg <- simulate_match(team2, team1, home_model, away_model, data, prediction_cache)
  
  aggregate_score <- c(first_leg[1] + second_leg[2], first_leg[2] + second_leg[1])
  
  if (aggregate_score[1] != aggregate_score[2]) {
    return(ifelse(aggregate_score[1] > aggregate_score[2], team1, team2))
  }
  
  return(resolve_tiebreaker(team1, team2, data))  # Tiebreaker if aggregate is level
}


# TOURNAMENT MONTE CARLO SIMULATION ########################

# Simulate an entire Champions League knockout tournament:
# Round of 16 → Quarterfinals → Semifinals → Final
simulate_tournament <- function(round16_matchups, home_model, away_model, data, n_sim = 10000) {
  prediction_cache <- list()  # Cache predicted scores / results
  
  results_list <- replicate(n_sim, {
    # Round of 16 winners
    r16_winners <- apply(round16_matchups, 1, function(row) {
      simulate_two_leg_tie(row[1], row[2], home_model, away_model, data, prediction_cache)
    })
    
    # Quarterfinal winners (pairings based on R16 winners)
    qf_winners <- apply(matrix(r16_winners, ncol = 2, byrow = TRUE), 1, function(row) {
      simulate_two_leg_tie(row[1], row[2], home_model, away_model, data, prediction_cache)
    })
    
    # Semifinal winners
    sf_winners <- apply(matrix(qf_winners, ncol = 2, byrow = TRUE), 1, function(row) {
      simulate_two_leg_tie(row[1], row[2], home_model, away_model, data, prediction_cache)
    })
    
    # Single-match final (with possible tiebreaker)
    final_match <- simulate_match(sf_winners[1], sf_winners[2], home_model, away_model, data, prediction_cache)
    
    if (final_match[1] != final_match[2]) {
      return(ifelse(final_match[1] > final_match[2], sf_winners[1], sf_winners[2]))
    }
    
    return(resolve_tiebreaker(sf_winners[1], sf_winners[2], data))
  })
  
  # Summarize how often each team wins across all simulations
  results_table <- as.data.frame(table(results_list)) %>%
    rename(Team = results_list, Wins = Freq) %>%
    mutate(WinProbability = Wins / n_sim) %>%
    arrange(desc(WinProbability))
  
  return(results_table)
}


# RUN TOURNAMENT SIMULATION ################################

# Set seed and run full tournament simulation
set.seed(42)
tournament_results <- simulate_tournament(round16_matchups, home_zip_model, away_zip_model, team_data, n_sim = 10000)


# HANDLE MISSING TEAMS #####################################

# Ensure all Round of 16 teams appear in the final table,
# even if they never win in any simulation (probability = 0)
all_teams <- c("Feyenoord", "Club Brugge", "Lille", "PSV", "Atleti", "Benfica", "Leverkusen",
               "Aston Villa", "B. Dortmund", "Barcelona", "Paris", "Arsenal", "Real Madrid",
               "Bayern Munich", "Inter", "Liverpool")

tournament_results <- tibble(Team = all_teams) %>%
  left_join(tournament_results, by = "Team") %>%
  mutate(WinProbability = ifelse(is.na(WinProbability), 0, WinProbability))


# VISUALIZATION SETTINGS ###################################

# Define custom fill colors for each team
team_colors <- c(
  "Feyenoord"    = "#008000",  
  "Club Brugge"  = "#0072CE",  
  "Lille"        = "#FFFFFF",  
  "PSV"          = "#000000",  
  "Atleti"       = "#003C7D",  
  "Benfica"      = "#000000",  
  "Leverkusen"   = "#505050",  
  "Aston Villa"  = "#5A0E30",  
  "B. Dortmund"  = "#FFCC00",  
  "Barcelona"    = "#9EF39D",  
  "Paris"        = "#5A738E",  
  "Arsenal"      = "#A7E3F0",  
  "Real Madrid"  = "#6D6D6D",  
  "Bayern Munich"= "#FF0000",  
  "Inter"        = "#0055FF",  
  "Liverpool"    = "#D00027"  
)

# Define custom border colors for each team
border_colors <- c(
  "Feyenoord"    = "#004D00",  
  "Club Brugge"  = "#000000",  
  "Lille"        = "#1D2951",  
  "PSV"          = "#FF1493",  
  "Atleti"       = "#C2185B",  
  "Benfica"      = "#FF3333",  
  "Leverkusen"   = "#56C1E3",  
  "Aston Villa"  = "#3D0725",  
  "B. Dortmund"  = "#000000",  
  "Barcelona"    = "#123C75",  
  "Paris"        = "#3B5164",  
  "Arsenal"      = "#1A3D66",  
  "Real Madrid"  = "#4A4A4A",  
  "Bayern Munich"= "#8B0000",  
  "Inter"        = "#000000",  
  "Liverpool"    = "#8B0000"  
)


# TOURNAMENT WIN PROBABILITY PLOT ##########################

# Plot simulated win probabilities for each team as a horizontal bar chart
ggplot(tournament_results, aes(x = reorder(Team, -WinProbability), y = WinProbability, fill = Team)) +
  geom_bar(stat = "identity", aes(color = Team), size = 1.2) +  # Bars with colored borders
  geom_label(aes(label = scales::percent(WinProbability, accuracy = 0.1)), 
             hjust = -0.2, fill = "white", color = "black", size = 4) +  # Probability labels
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  scale_fill_manual(values = team_colors) +      # Apply custom fill colors
  scale_color_manual(values = border_colors) +   # Apply custom border colors
  labs(
    title   = "Champions League Win Probability",
    x       = "Team",
    y       = "Win Probability",
    caption = "Data collected from UEFA.com, FBref.com, and soccer-rating.com"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.caption    = element_text(hjust = 1, size = 10, face = "italic")
  )

# Saving tournament win probability chart as PNG
ggsave(
  filename = here("visuals", "UCL_Tournament_WinProbabilities.png"),
  plot = last_plot(),
  width = 12, height = 8, dpi = 300
)

sessionInfo()


# CLEAN UP #################################################

# rm(list = ls()) 
# p_unload(all) 
# graphics.off() 
# cat("\014") 

#-----------------#
## END OF PROGRAM ##
#-----------------#
