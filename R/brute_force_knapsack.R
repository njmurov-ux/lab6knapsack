#' Brute force knapsack problem solver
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
#' res <- brute_force_knapsack(x, W = 5)
#' res$value
#' res$elements
brute_force_knapsack <- function(x, W) {
  # Input validation
  if (!is.data.frame(x)) stop("x must be a data.frame with columns 'v' and 'w'.")
  if (!all(c("v", "w") %in% names(x))) stop("x must contain numeric columns 'v' and 'w'.")
  if (!is.numeric(x$v) || !is.numeric(x$w)) stop("'v' and 'w' must be numeric.")
  if (any(!is.finite(x$v)) || any(!is.finite(x$w))) stop("'v' and 'w' must be finite.")
  if (any(x$v <= 0) || any(x$w <= 0)) stop("'v' and 'w' must be strictly positive.")
  if (length(W) != 1 || !is.numeric(W) || !is.finite(W) || W <= 0) stop("W must be a positive, finite number.")

  n <- nrow(x)
  if (n == 0) return(list(value = 0, elements = integer(0)))
  if (n > 30) stop("Brute force is infeasible for n > 30.")

  best_value <- 0
  best_weight <- Inf
  best_elements <- integer(0)

  total_states <- 2^n
  for (i in 0:(total_states - 1)) {
    bits <- as.integer(intToBits(i))[1:n]
    tw <- sum(bits * x$w)
    if (tw <= W) {
      tv <- sum(bits * x$v)
      # Tie-break: maximize value, then minimize weight, then fewer items
      if (tv > best_value || (tv == best_value && (tw < best_weight || (tw == best_weight && sum(bits) < length(best_elements))))) {
        best_value <- tv
        best_weight <- tw
        best_elements <- which(bits == 1L)
      }
    }
  }
  list(value = as.numeric(best_value), elements = as.integer(best_elements))
}
