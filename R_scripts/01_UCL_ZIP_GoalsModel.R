# Title:   Modeling Champions League Match Goals with Zero-Inflated Poisson Regression
# File:    01_UCL_ZIP_GoalsModel.R
# Project: UCL_TournamentOutcome_Simulation_2025


# INSTALL AND LOAD PACKAGES ################################

# Install pacman ("package manager") & other packages as needed
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, pscl, readxl, MASS, dplyr, ggplot2, GGally, car, Metrics, caret, here)

stopifnot(basename(here()) == "UCL_TournamentOutcome_Simulation_2025")

# Set seed for reproducibility of model fitting and CV splits
set.seed(124)

# LOAD & PREPARE MATCH DATA ###############################

# Load match-level Champions League data from Excel and convert to tibble
match_data <- read_excel(
  here("data", "01_ucl_match_data.xlsx")
) %>%
  as_tibble()

# Select relevant features for modeling home and away goals
match_data <- match_data %>%
  dplyr::select(
    home_team, away_team,
    home_goals, away_goals,
    home_xG, away_xG,
    away_save_rate, home_save_rate,
    home_possession,
    home_attacking_efficiency, away_attacking_efficiency,
    home_GsubxG,
    home_shot_conversion_rate, away_shot_conversion_rate,
    home_shots_on_target, away_shots_on_target,
    rating_difference,
    current_home_rating, current_away_rating
  )


# HOME GOALS MODEL (ZIP) ###################################

# Fit a Zero-Inflated Poisson (ZIP) model for home goals
# using home expected goals (home_xG), away save rate, and their interaction
home_zip_model <- zeroinfl(
  home_goals ~ home_xG * away_save_rate, 
  data = match_data, 
  dist = "poisson"
)
summary(home_zip_model)

# Predict expected home goals from the fitted home ZIP model
match_data$home_predicted_goals <- predict(
  home_zip_model,
  newdata = match_data,
  type = "response"
)

# Inspect a few predicted home goals alongside team names
head(match_data[c("home_team", "away_team", "home_predicted_goals")])

# Compute MAE for home goals model
mae_value <- mean(abs(match_data$home_goals - match_data$home_predicted_goals))
print(paste("Mean Absolute Error (MAE):", mae_value))

# Compare MAE to a naive baseline that always predicts mean(home_goals)
mean_baseline <- mean(match_data$home_goals)
naive_predictions <- rep(mean_baseline, nrow(match_data))
mae_naive <- mae(match_data$home_goals, naive_predictions)
print(paste("MAE (Mean Baseline):", mae_naive))


# AWAY GOALS MODEL (ZIP) ###################################

# Fit a Zero-Inflated Poisson (ZIP) model for away goals
# using away expected goals (away_xG), home save rate, and their interaction
away_zip_model <- zeroinfl(
  away_goals ~ away_xG * home_save_rate, 
  data = match_data, 
  dist = "poisson"
)
summary(away_zip_model)

# Compute pseudo R² values for home and away ZIP models
pscl::pR2(home_zip_model)  # Home model pseudo R²
pscl::pR2(away_zip_model)  # Away model pseudo R²

# Predict expected away goals from the fitted away ZIP model
match_data$away_predicted_goals <- predict(
  away_zip_model,
  newdata = match_data,
  type = "response"
)

# Inspect a few predicted away goals alongside team names
head(match_data[c("home_team", "away_team", "away_predicted_goals")])

# Compute MAE for away goals model
mae_value <- mean(abs(match_data$away_goals - match_data$away_predicted_goals))
print(paste("Mean Absolute Error (MAE):", mae_value))

# Compare MAE to a naive baseline that always predicts mean(away_goals)
mean_baseline <- mean(match_data$away_goals)
naive_predictions <- rep(mean_baseline, nrow(match_data))
mae_naive <- mae(match_data$away_goals, naive_predictions)
print(paste("MAE (Mean Baseline):", mae_naive))


# SAVE PREDICTIONS #########################################

# Save the match data including predicted goals to a CSV file
write.csv(
  match_data,
  here("data", "champions_league_predictions.csv"),
  row.names = FALSE
)


# MODEL DIAGNOSTICS & CROSS-VALIDATION #####################

# Set seed for reproducibility of cross-validation folds
set.seed(42)

# Define number of folds for K-fold cross-validation
K <- 5  

# Create K folds (indices for training sets) based on away goals
folds <- createFolds(
  match_data$away_goals,
  k = K,
  list = TRUE,
  returnTrain = TRUE
)

# Initialize storage for MAE values and residuals across folds
mae_values     <- numeric(K)
all_residuals  <- c()
all_predictions <- c()

# Perform K-fold cross-validation for the away goals ZIP model
for (i in 1:K) {
  cat("Processing Fold", i, "\n")
  
  # Split data into training and test sets for this fold
  train_index <- folds[[i]]
  train_data  <- match_data[train_index, ]
  test_data   <- match_data[-train_index, ]
  
  # Fit a ZIP model on the training data (away goals)
  zip_model <- zeroinfl(
    away_goals ~ away_xG * home_save_rate, 
    data = train_data,
    dist = "poisson"
  )
  
  # Generate predictions on the test data for this fold
  # (using the away_goals ZIP specification)
  predictions <- predict(
    away_zip_model,
    newdata = test_data,
    type = "response"
  )
  
  # Compute residuals for this fold (actual - predicted)
  residuals <- test_data$away_goals - predictions
  all_residuals  <- c(all_residuals, residuals)
  all_predictions <- c(all_predictions, predictions)
  
  # Compute MAE for this fold and store it
  mae_values[i] <- mean(abs(residuals))
}

# Compute and report average MAE across all folds
mean_mae <- mean(mae_values)
print(paste("Average MAE Across Folds:", round(mean_mae, 3)))

# Residual analysis dataframe for plotting
residual_data <- data.frame(
  Predictions = all_predictions,
  Residuals   = all_residuals
)

# 1. Residuals vs. Predicted Goals plot for the away model
ggplot(residual_data, aes(x = Predictions, y = Residuals)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Residuals vs Predicted Away Goals",
    x     = "Predicted Away Goals",
    y     = "Residuals"
  )

# 2. Q-Q plot to assess normality of residuals
qqnorm(all_residuals)
qqline(all_residuals, col = "red")

# 3. Print mean residual (should be close to 0 if model is unbiased)
mean_residual <- mean(all_residuals)
print(paste("Mean Residual:", round(mean_residual, 3)))

sessionInfo()


# CLEAN UP #################################################

# rm(list = ls()) 
# p_unload(all) 
# graphics.off() 
# cat("\014") 

#-----------------#
## END OF PROGRAM ##
#-----------------#
