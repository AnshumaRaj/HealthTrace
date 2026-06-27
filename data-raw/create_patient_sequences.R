# Set the random seed so the generated dataset is reproducible every time
set.seed(42)

# Define the health states used in the package
states <- c("Healthy", "At-Risk", "Diabetic", "Critical", "Recovered")

# Define the transition probabilities for each current state
trans_prob <- list(
  "Healthy"   = c(Healthy = 0.68, "At-Risk" = 0.25, Diabetic = 0.03, Critical = 0.00, Recovered = 0.04),
  "At-Risk"   = c(Healthy = 0.18, "At-Risk" = 0.42, Diabetic = 0.30, Critical = 0.02, Recovered = 0.08),
  "Diabetic"  = c(Healthy = 0.04, "At-Risk" = 0.14, Diabetic = 0.48, Critical = 0.22, Recovered = 0.12),
  "Critical"  = c(Healthy = 0.02, "At-Risk" = 0.05, Diabetic = 0.18, Critical = 0.50, Recovered = 0.25),
  "Recovered" = c(Healthy = 0.48, "At-Risk" = 0.28, Diabetic = 0.10, Critical = 0.02, Recovered = 0.12)
)

# Set the number of patient journeys to generate
n_patients <- 75

# Create an empty list to store all patient sequences
patient_sequences <- vector("list", n_patients)

# Start a loop to generate one journey for each patient
for (i in 1:n_patients) {
  
  # Randomly choose the length of the current patient journey between 12 and 30
  seq_length <- sample(12:30, 1)
  
  # Randomly choose the starting state with more patients beginning as Healthy or At-Risk
  start_state <- sample(
    states,
    size = 1,
    prob = c(0.50, 0.28, 0.10, 0.04, 0.08)
  )
  
  # Create an empty character vector to hold the current patient journey
  journey <- character(seq_length)
  
  # Assign the starting state as the first observation in the journey
  journey[1] <- start_state
  
  # Generate the remaining states in the journey one by one
  for (t in 2:seq_length) {
    
    # Get the patient's current state from the previous time step
    current_state <- journey[t - 1]
    
    # Get the transition probabilities for that current state
    current_prob <- trans_prob[[current_state]]
    
    # Sample the next state according to the transition probabilities
    next_state <- sample(
      x = names(current_prob),
      size = 1,
      prob = current_prob
    )
    
    # Store the sampled next state in the journey
    journey[t] <- next_state
  }
  
  # Save the completed journey into the patient_sequences list
  patient_sequences[[i]] <- journey
}

# Save the dataset as an .rda file inside the data folder of the package
save(patient_sequences, file = "data/patient_sequences.rda")