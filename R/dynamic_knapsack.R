#' Dynamic knapsack problem solver
#'
#' @param x dataframe with two columns, w for weight and v for value
#' @param W maximum knapsack weight
#'
#' @returns list with "value" as total value and "elements" as selected elements
#' @export
#'
#' @examples
#' x <- data.frame(
#'   v = c(6, 10, 12),
#'   w = c(1, 2, 3)
#' )
#' res <- dynamic_knapsack(x, W = 5)
#' res$value
#' res$elements
dynamic_knapsack <- function(x, W) {
  # Input validation (same as brute_force_knapsack)
  if (!is.data.frame(x)) stop("x must be a data.frame with columns 'v' and 'w'.")
  if (!all(c("v", "w") %in% names(x))) stop("x must contain numeric columns 'v' and 'w'.")
  if (!is.numeric(x$v) || !is.numeric(x$w)) stop("'v' and 'w' must be numeric.")
  if (any(!is.finite(x$v)) || any(!is.finite(x$w))) stop("'v' and 'w' must be finite.")
  if (any(x$v <= 0) || any(x$w <= 0)) stop("'v' and 'w' must be strictly positive.")
  if (length(W) != 1 || !is.numeric(W) || !is.finite(W) || W <= 0) stop("W must be a positive, finite number.")

  if (nrow(x) == 0) return(list(value = 0, elements = integer(0)))

  n <- nrow(x)
  W <- as.integer(W)
  x$w <- as.integer(x$w)

  # --- Initialize DP table ---
  dp <- matrix(0, nrow = n + 1, ncol = W + 1)

  # --- Fill DP table ---
  for (i in 1:n) {
    for (w in 0:W) {
      if (x$w[i] <= w) {
        dp[i + 1, w + 1] <- max(
          dp[i, w + 1],
          dp[i, w - x$w[i] + 1] + x$v[i]
        )
      } else {
        dp[i + 1, w + 1] <- dp[i, w + 1]
      }
    }
  }

  # --- Backtrack to find selected items ---
  value <- dp[n + 1, W + 1]
  elements <- integer(0)
  w <- W

  for (i in n:1) {
    if (dp[i + 1, w + 1] != dp[i, w + 1]) {
      elements <- c(elements, i)
      w <- w - x$w[i]
    }
  }

  list(value = as.numeric(value), elements = sort(elements))
}
