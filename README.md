# HealthTrace 🩺

An end-to-end R package designed for sequential health data analysis, forecasting, and visualization using Markov chains. 

## Features
* **Markov Model Training:** Learn transition probabilities and count matrices directly from sequential patient data.
* **Outcome Prediction:** Predict top-k next states and assess risk levels with built-in multi-step forecasting.
* **Monte Carlo Simulations:** Simulate long-term patient journeys and visualize Central Limit Theorem (CLT) convergence for risk scores.
* **Advanced Visualizations:** Map state behaviors using PCA/UMAP dimensionality reduction and generate transition probability heatmaps.

## Installation

You can install the development version of HealthTrace from GitHub using `devtools`:

```R
# Install devtools if not already installed
# install.packages("devtools")

devtools::install_github("AnshumaRaj/HealthTrace")

library(HealthTrace)

# Train a Markov model on sequential data
model <- train_model(patient_sequences)

# Predict the most likely next state
predict_next_state(model, current_state = "Diabetic", method = "top_k", k = 3)

# Run Monte Carlo simulations to forecast long-term outcomes
sim_results <- simulate_journey(model, start_state = "Healthy", steps = 20, n_simulations = 500)
print(sim_results$outcome_plot)
