#' Simulate Patient Health Journeys
#'
#' @title Simulate Patient Health Journeys
#'
#' @description
#' Simulates many possible future patient journeys from a
#' starting health state using Monte Carlo simulation.
#' The function also demonstrates convergence of the
#' average simulated risk score using a running mean,
#' which gives a simple Central Limit Theorem style view
#' of stability across repeated simulations.
#'
#' @param model A trained object of class \code{"health_model"}.
#' @param start_state A character string giving the starting
#'   health state. Default is \code{"Healthy"}.
#' @param steps A positive integer giving the number of
#'   future transitions to simulate. Default is 20.
#' @param n_simulations A positive integer giving the number
#'   of Monte Carlo simulations to run. Default is 500.
#'
#' @return A named list with:
#' \describe{
#'   \item{risk_score}{Mean simulated risk score across all journeys}
#'   \item{outcome_probs}{Named vector of final-state proportions}
#'   \item{outcome_plot}{A ggplot2 bar chart of final-state proportions}
#'   \item{clt_plot}{A ggplot2 line chart of running mean risk scores}
#' }
#'
#' @examples
#' model <- train_model(patient_sequences)
#'
#' # Example 1
#' r1 <- simulate_journey(model, "Healthy")
#' print(r1$outcome_plot)
#' print(r1$clt_plot)
#'
#' # Example 2
#' r2 <- simulate_journey(model, "Diabetic",
#'                        steps = 15, n_simulations = 300)
#' r2$risk_score
#'
#' @export
simulate_journey <- function(model,
                             start_state = "Healthy",
                             steps = 20,
                             n_simulations = 500) {
  
  # Check that the supplied model is a trained health_model object
  if (!inherits(model, "health_model")) {
    stop("model must be a health_model object")
  }
  
  # Check that the starting state is one of the states learned by the model
  if (!(start_state %in% model$states)) {
    stop("start_state must be one of model$states")
  }
  
  # Check that the number of steps is a positive integer
  if (!is.numeric(steps) || length(steps) != 1 || steps < 1 || steps != as.integer(steps)) {
    stop("steps must be a positive integer")
  }
  
  # Check that the number of simulations is a positive integer
  if (!is.numeric(n_simulations) || length(n_simulations) != 1 ||
      n_simulations < 1 || n_simulations != as.integer(n_simulations)) {
    stop("n_simulations must be a positive integer")
  }
  
  # Define the risk score attached to each health state
  risk_weights <- c(
    "Healthy"   = 0,
    "Recovered" = 10,
    "At-Risk"   = 25,
    "Diabetic"  = 50,
    "Critical"  = 100
  )
  
  # Create an empty list to store all simulated patient journeys
  all_journeys <- vector("list", n_simulations)
  
  # Print a progress message before simulation starts
  message("Running ", n_simulations, " simulations from state ", start_state, " ...")
  
  # Run Monte Carlo simulations where each loop is one possible patient future
  for (sim in 1:n_simulations) {
    
    # Create an empty character vector to store one simulated journey
    journey <- character(steps + 1)
    
    # Set the first state of the journey as the chosen starting state
    journey[1] <- start_state
    
    # Simulate the patient's movement one step at a time
    for (t in 1:steps) {
      
      # Get the patient's current state at this step
      current <- journey[t]
      
      # Extract the transition probabilities from the model for the current state
      probs <- model$transition_matrix[current, ]
      
      # If the current row has no outgoing probability, keep the patient in the same state
      if (sum(probs) == 0) {
        journey[(t + 1):(steps + 1)] <- current
        break
      }
      
      # Sample the next state using the model probabilities
      journey[t + 1] <- sample(names(probs), 1, prob = probs)
    }
    
    # Store the completed simulated journey
    all_journeys[[sim]] <- journey
  }
  
  # Extract the final state from each simulated journey
  final_states <- sapply(all_journeys, function(j) tail(j, 1))
  
  # Count the final states and convert them into proportions
  final_table <- table(final_states)
  outcome_probs <- as.numeric(final_table) / n_simulations
  names(outcome_probs) <- names(final_table)
  
  # Expand the outcome vector so all model states appear, including zero-probability states
  full_outcome_probs <- rep(0, length(model$states))
  names(full_outcome_probs) <- model$states
  full_outcome_probs[names(outcome_probs)] <- outcome_probs
  outcome_probs <- full_outcome_probs
  
  # Compute one average risk score for each simulation using the risk weights
  sim_scores <- sapply(all_journeys, function(j) {
    mean(risk_weights[j], na.rm = TRUE)
  })
  
  # Compute the overall average simulated risk score across all journeys
  risk_score <- mean(sim_scores)
  
  # Compute the running mean of the simulated risk scores to show convergence
  running_mean <- cumsum(sim_scores) / seq_along(sim_scores)
  
  # Create a data frame for the final-state outcome plot
  outcome_df <- data.frame(
    state = names(outcome_probs),
    prob = as.numeric(outcome_probs),
    stringsAsFactors = FALSE
  )
  
  # Define the severity order so states appear in a meaningful order on the plot
  severity <- c("Healthy", "Recovered", "At-Risk", "Diabetic", "Critical")
  
  # Convert the state column to a factor using the desired severity order
  outcome_df$state <- factor(outcome_df$state, levels = severity)
  
  # Sort the outcome data frame by severity order
  outcome_df <- outcome_df[order(outcome_df$state), ]
  
  # Build a bar chart showing the proportion of each final health state
  outcome_plot <- ggplot2::ggplot(
    outcome_df,
    ggplot2::aes(x = state, y = prob, fill = state)
  ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(values = c(
      "Healthy"   = "#66C2A5",
      "Recovered" = "#A6D854",
      "At-Risk"   = "#FFD92F",
      "Diabetic"  = "#FC8D62",
      "Critical"  = "#E41A1C"
    )) +
    ggplot2::labs(
      title = paste("Outcomes after", steps, "steps from", start_state),
      subtitle = paste(n_simulations, "Monte Carlo simulations"),
      x = "Final Health State",
      y = "Proportion of Patients"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "none")
  
  # Create a data frame for the running mean plot
  clt_df <- data.frame(
    sim = 1:n_simulations,
    mean = running_mean
  )
  
  # Build a line plot showing how the running mean risk score converges
  clt_plot <- ggplot2::ggplot(
    clt_df,
    ggplot2::aes(x = sim, y = mean)
  ) +
    ggplot2::geom_line(color = "#377EB8", linewidth = 0.8) +
    ggplot2::geom_hline(
      yintercept = risk_score,
      linetype = "dashed",
      color = "red",
      linewidth = 0.8
    ) +
    ggplot2::labs(
      title = "CLT: Mean Risk Score Converges",
      subtitle = paste("Dashed line = stable mean", round(risk_score, 1)),
      x = "Number of Simulations",
      y = "Running Mean Risk Score"
    ) +
    ggplot2::theme_minimal()
  
  # Print a short summary message about the average risk score
  message("Mean risk score from ", start_state, ": ", round(risk_score, 1), "/100")
  
  # Print a short summary message about the most common final state
  message("Most common final state: ", names(which.max(outcome_probs)))
  
  # Return all main simulation outputs in one named list
  return(list(
    risk_score = risk_score,
    outcome_probs = outcome_probs,
    outcome_plot = outcome_plot,
    clt_plot = clt_plot
  ))
}