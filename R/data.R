#' Patient Health State Sequences
#'
#' @title Patient Health State Sequences
#'
#' @description
#' A synthetic dataset of 75 patient health journeys.
#' Each element is a character vector representing
#' one patient moving through health states over time.
#' The dataset is generated using realistic transition
#' probabilities for demonstration purposes.
#'
#' @format A list of 75 character vectors.
#' Each vector contains between 12 and 30 health
#' state observations from:
#' \describe{
#'   \item{Healthy}{No current condition}
#'   \item{At-Risk}{Early warning signs present}
#'   \item{Diabetic}{Diagnosed with diabetes}
#'   \item{Critical}{Severe condition requiring urgent care}
#'   \item{Recovered}{Recovered or improved condition}
#' }
#'
#' @source
#' Synthetically generated for the HealthTrace package
#' using predefined transition probabilities.
#'
#' @examples
#' data(patient_sequences)
#' length(patient_sequences)
#' patient_sequences[[1]]
#' table(unlist(patient_sequences))
"patient_sequences"
