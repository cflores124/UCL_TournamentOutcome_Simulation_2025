# UEFA Champions League Tournament Outcome Simulation (2024–2025)

## Overview
This project models and simulates the outcome of the **2024–2025 UEFA Champions League** using advanced statistical methods and Monte Carlo simulation.

Match-by-match data from the current Champions League season are used to fit **Zero-Inflated Poisson (ZIP) regression models** for goal scoring. These models power a full tournament simulation that accounts for match outcomes, two-leg ties, extra time, penalties, and knockout progression.

The Monte Carlo simulation is run **10,000 times** to estimate realistic probabilities of each team winning the Champions League. Final probabilities are compared against implied betting odds to evaluate model alignment and predictive validity.

---

## Data
- **Source:** UEFA.com (official match-by-match statistics)
- **Season:** 2024–2025 UEFA Champions League
- **Granularity:** Match-level (home & away teams)
- **Scope:** Group stage through knockout rounds (≈160 matches)

### Key Metrics
- Goals scored (home & away)
- Expected Goals (xG)
- Shots on target
- Opponent save rate
- Team ratings
- Match location (home / away)

All data are stored and staged in Excel for transparency, auditing, and reproducibility.

---

## Methodology

### Data Processing
1. Match-level data imported from Excel into R.
2. Team statistics aggregated and averaged across matches.
3. Separate datasets created for home and away team modeling.
4. Dataset completeness verified prior to model fitting.
5. Round of 16 matchups predefined based on official fixtures.

---

### Statistical Modeling

#### Zero-Inflated Poisson (ZIP) Regression
- **Purpose:** Model goal counts while accounting for excess zero-goal outcomes.
- **Separate Models:**  
  - Home goals ZIP model  
  - Away goals ZIP model
- **Predictors Include:**  
  - Expected goals (xG)  
  - Opponent save rate  
  - Team rating adjustments

ZIP models generate expected goals, which are then used to simulate actual goal counts via Poisson draws.

---

## Simulation Framework

### Single Match Simulation
- Filters relevant team data.
- Predicts expected goals using ZIP regressions.
- Adjusts goal expectations based on team rating differentials.
- Simulates final scorelines.
- Caches predictions for computational efficiency.

### Two-Leg Tie Logic
- Simulates home-and-away legs.
- Determines winners via aggregate score.
- Applies extra time and penalty shootouts when necessary.
- Penalty shootout probabilities adjusted using rating differences.

### Tournament Structure
- Round of 16 → Quarterfinals → Semifinals → Final
- Two-leg ties through semifinals
- Single-match final
- Later-round matchups randomized following UEFA format rules

---

## Monte Carlo Simulation
- **Iterations:** 10,000
- **Reproducibility:** Fixed random seed
- Teams with zero simulated tournament wins are reintegrated to ensure full probability coverage.
- Final output represents estimated **Champions League title probabilities** for all teams.

---

## Visualizations
- **Bar Chart:** Team-level Champions League win probabilities
- Team-specific color assignments for clarity and presentation quality

These visuals summarize simulation outcomes and support comparison with external benchmarks.

---

## Key Findings
- The model identifies a small group of elite contenders with materially higher championship probabilities.
- Several teams exhibit meaningful divergence between model probabilities and betting odds, reflecting differences in xG weighting, rating adjustments, and variance assumptions.
- Overall results align well with market expectations for top-tier clubs while highlighting undervalued and overvalued teams.

---

## Model Validation & Limitations

### Model vs. Betting Odds
- Certain teams closely match implied betting probabilities.
- Others diverge due to:
  - Heavier reliance on xG-driven goal expectations
  - Team rating influence on close matches
  - Simplified assumptions around penalty shootouts

### Limitations
- Home model exhibits mild underdispersion; away model slight overdispersion.
- Recent form and injury effects are not explicitly modeled.
- Penalty shootout outcomes remain probabilistic approximations.

### Future Improvements
- Incorporate recent match form and squad availability.
- Explore alternative distributions (Negative Binomial, CMP).
- Refine penalty shootout modeling using historical shootout data.
- Expand simulation to support live updating during tournament play.

---

## Repository Structure
```text
UCL_TournamentOutcome_Simulation_2025/
├── data/
│   ├── 01_ucl_match_data.xlsx
│   └── 02_ucl_prediction_check.xlsx
├── R_scripts/
│   ├── 01_UCL_ZIP_GoalsModel.R
│   └── 02_UCL_Tournament_MonteCarlo.R
├── visuals/
│   └── 01_UCL_Tournament_WinProbabilities_2025.png
├── report/
│   └── CL_Champion_Prediction_Analytics_2025.pdf
└── README.md
