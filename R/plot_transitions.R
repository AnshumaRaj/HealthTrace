#' Plot the Health State Transition Matrix
#'
#' @title Plot the Health State Transition Matrix
#'
#' @description
#' Visualizes the transition probability matrix as a heatmap.
#' This shows how likely each state-to-state health transition
#' is, using color intensity and cell labels.
#'
#' @param model A trained object of class \code{"health_model"}.
#'
#' @return A ggplot2 heatmap object showing transition probabilities.
#'
#' @examples
#' model <- train_model(patient_sequences)
#'
#' # Example 1
#' p <- plot_transitions(model)
#' print(p)
#'
#' # Example 2: custom sequences
#' custom <- list(
#'   c("Healthy", "At-Risk", "Diabetic", "Critical"),
#'   c("Healthy", "Healthy", "At-Risk", "Recovered")
#' )
#' m2 <- train_model(custom)
#' plot_transitions(m2)
#'
#' @export
plot_transitions <- function(model) {
  
  # Check that the supplied model is a trained health_model object
  if (!inherits(model, "health_model")) {
    stop("model must be a health_model object")
  }
  
  # Extract the transition probability matrix from the model
  P <- model$transition_matrix
  
  # Convert the matrix into long format because ggplot needs one row per cell
  long_df <- data.frame(
    from = rep(rownames(P), times = ncol(P)),
    to = rep(colnames(P), each = nrow(P)),
    prob = as.vector(P),
    stringsAsFactors = FALSE
  )
  
  # Define the clinical severity order for displaying states consistently
  severity_order <- c("Healthy", "Recovered", "At-Risk", "Diabetic", "Critical")
  
  # Keep only the states that are actually present in the fitted model
  severity_order <- severity_order[severity_order %in% model$states]
  
  # Convert the current-state column to an ordered factor using severity order
  long_df$from <- factor(long_df$from, levels = severity_order)
  
  # Convert the next-state column to an ordered factor using severity order
  long_df$to <- factor(long_df$to, levels = severity_order)
  
  # Build the transition heatmap using probability as the fill color
  p <- ggplot2::ggplot(
    long_df,
    ggplot2::aes(x = to, y = from, fill = prob)
  ) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = ifelse(prob > 0, round(prob, 2), ""),
        color = ifelse(prob > 0.5, "white", "black")
      ),
      size = 4,
      fontface = "bold"
    ) +
    ggplot2::scale_fill_gradient(
      low = "#f7fbff",
      high = "#E41A1C",
      name = "Probability",
      limits = c(0, 1)
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::labs(
      title = "HealthTrace - Transition Heatmap",
      subtitle = paste(
        "How likely is each health state change?",
        "Darker = more likely"
      ),
      x = "Next State",
      y = "Current State"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 30, hjust = 1, size = 11),
      axis.text.y = ggplot2::element_text(size = 11),
      plot.title = ggplot2::element_text(size = 13, face = "bold")
    )
  
  # Return the completed ggplot heatmap
  return(p)
}