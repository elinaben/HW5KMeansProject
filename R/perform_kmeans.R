# =============================================================================
#' @title perform_kmeans
#'
#' @description Performs K-means clustering on a numeric data frame or matrix.
#'
#' @param data    A numeric data frame or matrix with observations as rows
#'                and features as columns.
#' @param k       Integer. The number of clusters to create. Must be >= 2.
#' @param nstart  Integer. Number of random starting configurations to try.
#'                Higher values give more stable results. Default is 25.
#' @param seed    Integer. Random seed for reproducibility. Default is 42.
#'
#' @return A list containing:
#'   \item{model}{The kmeans model object}
#'   \item{clusters}{Integer vector of cluster assignments for each observation}
#'   \item{centers}{Matrix of cluster centroids}
#'   \item{tot_withinss}{Total within-cluster sum of squares}
#'   \item{betweenss}{Between-cluster sum of squares}
#'   \item{k}{Number of clusters used}
#'
#' @examples
#'   result <- perform_kmeans(iris[, 1:4], k = 3)
#'   result$clusters
#'   result$centers
# =============================================================================
#' @export
perform_kmeans <- function(data, k, nstart = 25, seed = 42) {
  # --- Input validation ---
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("data must be a data frame or matrix")
  }
  if (!all(sapply(data, is.numeric))) {
    stop("All columns in data must be numeric")
  }
  if (!is.numeric(k) || length(k) != 1 || k < 2 || k != round(k)) {
    stop("k must be an integer >= 2")
  }
  if (k > nrow(data)) {
    stop("k cannot be greater than the number of observations")
  }
  if (any(is.na(data))) {
    warning("Data contains NA values. Removing rows with NAs.")
    data <- na.omit(data)
  }

  # --- Perform clustering ---
  set.seed(seed)
  km <- kmeans(data, centers = k, nstart = nstart)

  # --- Return results as a structured list ---
  list(
    model        = km,
    clusters     = km$cluster,
    centers      = km$centers,
    tot_withinss = km$tot.withinss,
    betweenss    = km$betweenss,
    k            = k
  )
}




# =============================================================================
# Unit Tests
# =============================================================================
run_tests <- function() {
  cat("Running unit tests...\n\n")
  tests_passed <- 0
  tests_failed <- 0

  # Helper function
  assert <- function(description, condition) {
    if (condition) {
      cat(sprintf("  PASS: %s\n", description))
      tests_passed <<- tests_passed + 1
    } else {
      cat(sprintf("  FAIL: %s\n", description))
      tests_failed <<- tests_failed + 1
    }
  }

  # --- Test data ---
  test_data <- iris[, 1:4]

  # --- Tests for perform_kmeans ---
  cat("Testing perform_kmeans():\n")

  # Test 1: Returns a list with expected components
  res <- perform_kmeans(test_data, k = 3)
  assert("Returns a list", is.list(res))
  assert("Contains 'clusters' element", !is.null(res$clusters))
  assert("Contains 'centers' element", !is.null(res$centers))
  assert("Contains 'k' element", !is.null(res$k))

  # Test 2: Correct number of clusters
  assert("Creates correct number of clusters (k=3)",
         length(unique(res$clusters)) == 3)

  # Test 3: Every observation gets assigned
  assert("All observations assigned a cluster",
         length(res$clusters) == nrow(test_data))

  # Test 4: Centers have correct dimensions
  assert("Centers matrix has k rows",
         nrow(res$centers) == 3)
  assert("Centers matrix has correct columns",
         ncol(res$centers) == ncol(test_data))

  # Test 5: Cluster assignments are integers 1 to k
  assert("Cluster values are between 1 and k",
         all(res$clusters >= 1 & res$clusters <= 3))

  # Test 6: Reproducibility with same seed
  res2 <- perform_kmeans(test_data, k = 3, seed = 42)
  assert("Same seed produces same clusters",
         all(res$clusters == res2$clusters))

  # Test 7: Different k produces different results
  res3 <- perform_kmeans(test_data, k = 2)
  assert("k=2 produces 2 clusters",
         length(unique(res3$clusters)) == 2)

  # Test 8: Works with matrix input
  mat_result <- perform_kmeans(as.matrix(test_data), k = 3)
  assert("Works with matrix input",
         is.list(mat_result) && length(mat_result$clusters) == 150)

  # --- Summary ---
  cat(sprintf("\n=== Results: %d passed, %d failed out of %d tests ===\n",
              tests_passed, tests_failed, tests_passed + tests_failed))
}

