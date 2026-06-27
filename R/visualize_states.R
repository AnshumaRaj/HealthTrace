#' Visualize Health State Transition Patterns
#'
#' @title Visualize Health State Transition Patterns
#'
#' @description
#' Visualizes the transition behaviour of health states by treating
#' each row of the transition matrix as a behavioural fingerprint.
#' These fingerprints are reduced to two dimensions using either
#' PCA or UMAP so that states with similar transition behaviour
#' appear closer together on the plot.
#'
#' @param model A trained object of class \code{"health_model"}.
#' @param method A character string specifying the dimension
#'   reduction method. Must be either \code{"pca"} or
#'   \code{"umap"}. Default is \code{"pca"}.
#' @param seed A single integer used for reproducibility in UMAP.
#'   Default is 42.
#'
#' @return A ggplot2 object showing a 2D map of health states.
#'
#' @examples
#' model <- train_model(patient_sequences)
#'
#' # Example 1: PCA
#' p1 <- visualize_states(model, method = "pca")
#' print(p1)
#'
#' # Example 2: UMAP
#' p2 <- visualize_states(model, method = "umap")
#' print(p2)
#'
#' @export
visualize_states <- function(model,
                             method = "pca",
                             seed = 42) {
  
  # Check that the supplied model is a trained health_model object
  if (!inherits(model, "health_model")) {
    stop("model must be a health_model object")
  }
  
  # Check that the method is either pca or umap
  if (!(method %in% c("pca", "umap"))) {
    stop("method must be 'pca' or 'umap'")
  }
  
  # Check that the seed is a single integer value
  if (!is.numeric(seed) || length(seed) != 1 || seed != as.integer(seed)) {
    stop("seed must be a single integer")
  }
  
  # Extract the transition matrix from the model
  P <- model$transition_matrix
  
  # Each row of the transition matrix is the behaviour fingerprint of one health state
  # We are visualizing behaviour similarity, not just the state names themselves
  # States that appear close together have similar future transition patterns
  
  # Define manual colors for the health states
  state_colors <- c(
    "Healthy"   = "#66C2A5",
    "Recovered" = "#A6D854",
    "At-Risk"   = "#FFD92F",
    "Diabetic"  = "#FC8D62",
    "Critical"  = "#E41A1C"
  )
  
  # If the chosen method is PCA, compute the first two principal components
  if (method == "pca") {
    
    # Run PCA on the rows of the transition matrix using centering and scaling
    pca_result <- prcomp(P, center = TRUE, scale. = TRUE)
    
    # Extract the first two principal component coordinates
    coords <- as.data.frame(pca_result$x[, 1:2, drop = FALSE])
    
    # Rename the coordinate columns to generic dimension names
    colnames(coords) <- c("Dim1", "Dim2")
    
    # Extract the proportion of variance explained for axis labels
    var_exp <- summary(pca_result)$importance
    pc1_pct <- round(var_exp[2, 1] * 100, 1)
    pc2_pct <- round(var_exp[2, 2] * 100, 1)
    
    # Create informative axis labels for PCA
    xlab <- paste0("PC1 (", pc1_pct, "% variance)")
    ylab <- paste0("PC2 (", pc2_pct, "% variance)")
    
    # Create a descriptive subtitle for the PCA plot
    subtitle <- "PCA of transition probability rows"
  }
  
  # If the chosen method is UMAP, compute a 2D UMAP embedding
  if (method == "umap") {
    
    # With only 5 states, PCA and UMAP results may look different each run for UMAP
    # PCA is deterministic and always gives the same result
    # UMAP uses set.seed() here for reproducibility
    
    # Choose a safe small number of neighbors for a very small dataset
    n_neigh <- max(2, min(3, nrow(P) - 1))
    
    # Set the seed so the UMAP result is reproducible
    set.seed(seed)
    
    # Run UMAP on the rows of the transition matrix
    umap_coords <- uwot::umap(
      P,
      n_neighbors = n_neigh,
      n_components = 2,
      min_dist = 0.1,
      n_epochs = 200
    )
    
    # Convert the UMAP coordinates to a data frame
    coords <- as.data.frame(umap_coords)
    
    # Rename the coordinate columns to generic dimension names
    colnames(coords) <- c("Dim1", "Dim2")
    
    # Create simple axis labels for UMAP
    xlab <- "UMAP 1"
    ylab <- "UMAP 2"
    
    # Create a descriptive subtitle for the UMAP plot
    subtitle <- "UMAP of transition probability rows"
  }
  
  # Add the original state names so they can be shown as labels on the plot
  coords$state <- rownames(P)
  
  # Build the final visualization plot
  p <- ggplot2::ggplot(
    coords,
    ggplot2::aes(x = Dim1, y = Dim2, color = state, label = state)
  ) +
    ggplot2::geom_point(size = 6, alpha = 0.9) +
    ggplot2::geom_text(vjust = -1, fontface = "bold", size = 4, show.legend = FALSE) +
    ggplot2::scale_color_manual(
      values = state_colors,
      name = "Health State"
    ) +
    ggplot2::labs(
      title = paste("HealthTrace - State Map:", toupper(method)),
      subtitle = subtitle,
      x = xlab,
      y = ylab
    ) +
    ggplot2::theme_minimal()
  
  # Return the completed ggplot object
  return(p)
}
