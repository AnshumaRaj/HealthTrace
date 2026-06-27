#' Predict the Next Patient Health State
#'
#' @title Predict the Next Patient Health State
#'
#' @description
#' Predicts the most likely next health state for a patient
#' given their current health state and a trained
#' \code{health_model} object. The function also supports
#' top-k next-state predictions and multi-step prediction
#' using matrix multiplication.
#'
#' @param model A trained object of class \code{"health_model"}.
#' @param current_state A character string giving the current
#'   patient health state.
#' @param method A character string specifying the prediction
#'   method. Must be either \code{"max"} or \code{"top_k"}.
#'   Default is \code{"max"}.
#' @param k An integer giving the number of top states to return
#'   when \code{method = "top_k"}. Default is 3.
#' @param steps An integer giving how many steps ahead to predict.
#'   Default is 1.
#'
#' @return
#' If \code{steps > 1}, returns a named numeric vector of
#' transition probabilities after exactly \code{steps} moves.
#'
#' If \code{steps = 1} and \code{method = "max"}, returns a
#' single character state name.
#'
#' If \code{steps = 1} and \code{method = "top_k"}, returns a
#' data frame with columns:
#' \describe{
#'   \item{state}{Predicted health state}
#'   \item{probability}{Transition probability}
#'   \item{risk_level}{Risk category: Low, Medium, or High}
#' }
#'
#' @examples
#' model <- train_model(patient_sequences)
#'
#' # Example 1: most likely next state
#' predict_next_state(model, "Diabetic")
#'
#' # Example 2: top 3 with risk levels
#' predict_next_state(model, "At-Risk", method = "top_k", k = 3)
#'
#' # Example 3: 5 steps ahead
#' predict_next_state(model, "Healthy", steps = 5)
#'
#' @export
predict_next_state <- function(model,
                               current_state,
                               method = "max",
                               k = 3,
                               steps = 1) {
  
  # Check that the model is a trained health_model object
  if (!inherits(model, "health_model")) {
    stop("model must be a health_model object")
  }
  
  # Check that the current state is one of the states learned by the model
  if (!(current_state %in% model$states)) {
    stop("current_state must be one of model$states")
  }
  
  # Check that the method is one of the allowed choices
  if (!(method %in% c("max", "top_k"))) {
    stop("method must be either 'max' or 'top_k'")
  }
  
  # Check that k is a positive integer because top_k needs a valid number of states
  if (!is.numeric(k) || length(k) != 1 || k < 1 || k != as.integer(k)) {
    stop("k must be a positive integer")
  }
  
  # Check that steps is a positive integer because prediction steps must be valid
  if (!is.numeric(steps) || length(steps) != 1 || steps < 1 || steps != as.integer(steps)) {
    stop("steps must be a positive integer")
  }
  
  # If the user asks for more than one step ahead, use repeated matrix multiplication
  if (steps > 1) {
    
    # Start with the one-step transition matrix
    P_k <- model$transition_matrix
    
    # Multiply by the transition matrix repeatedly to get the exact k-step matrix
    for (i in 2:steps) {
      P_k <- P_k %*% model$transition_matrix
    }
    
    # The row for current_state in P^k gives probabilities after exactly k steps
    probs <- P_k[current_state, ]
    
    # Print a helpful message showing that multi-step prediction was completed
    message(
      "Patient in ", current_state,
      ": predicted state distribution after ",
      steps, " steps computed."
    )
    
    # Return the k-step probability vector
    return(probs)
  }
  
  # Extract the one-step transition probabilities for the given current state
  probs <- model$transition_matrix[current_state, ]
  
  # If method is max, return the single most likely next state
  if (method == "max") {
    
    # Identify the state with the largest one-step transition probability
    next_state <- names(which.max(probs))
    
    # Store the highest transition probability for the message
    next_prob <- max(probs)
    
    # Print a short summary of the prediction result
    message(
      "Patient in ", current_state,
      ": most likely moves to ", next_state,
      " with ", round(100 * next_prob, 2), "% probability."
    )
    
    # Return the most likely next state
    return(next_state)
  }
  
  # If method is top_k, return the top k states with probabilities and risk levels
  if (method == "top_k") {
    
    # Sort the probabilities from highest to lowest
    sorted_probs <- sort(probs, decreasing = TRUE)
    
    # Make sure k does not exceed the number of available states
    k_use <- min(k, length(sorted_probs))
    
    # Keep only the top k probabilities
    top_probs <- sorted_probs[1:k_use]
    
    # Extract the corresponding state names
    top_states <- names(top_probs)
    
    # Assign a risk level to each returned state
    risk_level <- ifelse(
      top_states %in% c("Healthy", "Recovered"),
      "Low",
      ifelse(
        top_states %in% c("At-Risk"),
        "Medium",
        "High"
      )
    )
    
    # Build the output data frame in a simple readable format
    result <- data.frame(
      state = top_states,
      probability = as.numeric(top_probs),
      risk_level = risk_level,
      stringsAsFactors = FALSE
    )
    
    # Print a helpful message showing the top predicted state
    message(
      "Patient in ", current_state,
      ": most likely moves to ", result$state[1],
      " with ", round(100 * result$probability[1], 2), "% probability."
    )
    
    # Return the top-k prediction table
    return(result)
  }
}