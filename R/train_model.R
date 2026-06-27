#' Train a Markov Model from Patient Sequences
#'
#' @title Train a Markov Model from Patient Sequences
#'
#' @description
#' Learns transition counts and transition probabilities
#' from a list of patient health state sequences.
#' Each sequence is a character vector of observed
#' health states over time.
#'
#' @param sequence_list A list of character vectors.
#'   Each element represents one patient journey.
#'   Default is \code{patient_sequences}.
#'
#' @return A list of class \code{"health_model"} with:
#' \describe{
#'   \item{states}{Character vector of unique states}
#'   \item{transition_matrix}{Matrix of transition probabilities}
#'   \item{count_matrix}{Matrix of raw transition counts}
#'   \item{n_patients}{Number of sequences used}
#'   \item{n_transitions}{Total number of transitions counted}
#' }
#'
#' @examples
#' # Example 1
#' model <- train_model(patient_sequences)
#' round(model$transition_matrix, 2)
#'
#' # Example 2
#' custom <- list(
#'   c("Healthy", "At-Risk", "Diabetic"),
#'   c("Healthy", "Healthy", "Recovered")
#' )
#' m2 <- train_model(custom)
#'
#' @export
train_model <- function(sequence_list = patient_sequences) {
  
  # Check that the input is a list because the function expects a list of sequences
  if (!is.list(sequence_list)) {
    stop("sequence_list must be a list")
  }
  
  # Check that the list is not empty because an empty list cannot be used to train a model
  if (length(sequence_list) == 0) {
    stop("sequence_list cannot be empty")
  }
  
  # Create an empty list to store cleaned versions of the sequences
  cleaned_sequences <- vector("list", length(sequence_list))
  
  # Loop through each sequence to convert it to character and remove missing values
  for (i in seq_along(sequence_list)) {
    
    # Convert the current sequence to character so all states are stored consistently
    current_sequence <- as.character(sequence_list[[i]])
    
    # Remove missing values because NA should not be treated as a health state
    current_sequence <- current_sequence[!is.na(current_sequence)]
    
    # Store the cleaned sequence back into the cleaned list
    cleaned_sequences[[i]] <- current_sequence
  }
  
  # Collect all states from all cleaned sequences and keep only unique sorted values
  all_states <- sort(unique(unlist(cleaned_sequences)))
  
  # Stop if no valid states remain after cleaning
  if (length(all_states) == 0) {
    stop("No valid states found")
  }
  
  # Create a square count matrix filled with zeros to store transition counts
  count_matrix <- matrix(
    0,
    nrow = length(all_states),
    ncol = length(all_states),
    dimnames = list(all_states, all_states)
  )
  
  # Initialize a counter to track the total number of transitions observed
  n_transitions <- 0
  
  # Loop through each cleaned sequence to count transitions from one state to the next
  for (i in seq_along(cleaned_sequences)) {
    
    # Extract the current cleaned sequence
    current_sequence <- cleaned_sequences[[i]]
    
    # Only sequences with at least two states contain at least one transition
    if (length(current_sequence) >= 2) {
      
      # Loop through adjacent pairs of states in the sequence
      for (t in 1:(length(current_sequence) - 1)) {
        
        # Store the current state as the starting point of the transition
        from_state <- current_sequence[t]
        
        # Store the next state as the ending point of the transition
        to_state <- current_sequence[t + 1]
        
        # Increase the corresponding cell in the count matrix by one
        count_matrix[from_state, to_state] <- count_matrix[from_state, to_state] + 1
        
        # Increase the total transition counter by one
        n_transitions <- n_transitions + 1
      }
    }
  }
  
  # Compute the total number of outgoing transitions from each state
  row_totals <- rowSums(count_matrix)
  
  # Start with a copy of the count matrix and convert it into a probability matrix
  transition_matrix <- count_matrix
  
  # Loop through each row to divide by the row sum and obtain transition probabilities
  for (i in 1:nrow(count_matrix)) {
    
    # Divide by the row sum only if the row has at least one observed transition
    if (row_totals[i] > 0) {
      transition_matrix[i, ] <- count_matrix[i, ] / row_totals[i]
    }
    
    # Leave rows with zero transitions as all zeros
    if (row_totals[i] == 0) {
      transition_matrix[i, ] <- 0
    }
  }
  
  # Build the final model object as a named list
  model <- list(
    states = all_states,
    transition_matrix = transition_matrix,
    count_matrix = count_matrix,
    n_patients = length(cleaned_sequences),
    n_transitions = n_transitions
  )
  
  # Assign the custom class name so other functions can recognize this object as a trained model
  class(model) <- "health_model"
  
  # Print a short summary message so the user knows training completed successfully
  message(
    "Model trained on ",
    length(cleaned_sequences),
    " patient sequences with ",
    n_transitions,
    " transitions across ",
    length(all_states),
    " states."
  )
  
  # Return the trained model object
  return(model)
}

