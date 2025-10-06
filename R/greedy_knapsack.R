#' Greedy knapsack (R or Rcpp)
#' @param x data.frame with numeric, strictly positive columns v (value) and w (weight)
#' @param W positive, finite numeric capacity
#' @param fast logical; if TRUE, use Rcpp implementation
#' @return list(value = numeric, elements = integer vector of 1-based indices)
#' @export
#' @examples
#' x <- data.frame(
#'   v = c(6, 10, 12),
#'   w = c(1, 2, 3)
#' )
#' res <- greedy_knapsack(x, W = 5, fast=TRUE)
#' res$value
#' res$elements
greedy_knapsack <- function(x, W, fast = FALSE) {
  # Input validation (same as brute_force_knapsack)
  if (!is.data.frame(x)) stop("x must be a data.frame with columns 'v' and 'w'.")
  if (!all(c("v", "w") %in% names(x))) stop("x must contain numeric columns 'v' and 'w'.")
  if (!is.numeric(x$v) || !is.numeric(x$w)) stop("'v' and 'w' must be numeric.")
  if (any(!is.finite(x$v)) || any(!is.finite(x$w))) stop("'v' and 'w' must be finite.")
  if (any(x$v <= 0) || any(x$w <= 0)) stop("'v' and 'w' must be strictly positive.")
  if (length(W) != 1 || !is.numeric(W) || !is.finite(W) || W <= 0) stop("W must be a positive, finite number.")
  if (!is.logical(fast) || length(fast) != 1L || is.na(fast)) stop("fast must be a single logical.")

  n <- nrow(x)
  if (n == 0) return(list(value = 0, elements = integer(0)))

  if (isTRUE(fast)) {
    # Call the Rcpp backend; will error if not compiled/available
    out <- greedy_knapsack_cpp(as.numeric(x$v), as.numeric(x$w), as.numeric(W))
    # Ensure types match contract
    return(list(value = as.numeric(out$value), elements = as.integer(out$elements)))
  }

  # Pure R fallback: ratio-first + best-single 1/2-approx
  ratio <- x$v / x$w
  order_idx <- order(ratio, decreasing = TRUE)

  total_w <- 0
  total_v <- 0
  chosen <- integer(0)

  for (j in order_idx) {
    if (total_w + x$w[j] <= W) {
      total_w <- total_w + x$w[j]
      total_v <- total_v + x$v[j]
      chosen <- c(chosen, j)
    }
  }

  fits <- which(x$w <= W)
  best_single_idx <- if (length(fits)) fits[which.max(x$v[fits])] else integer(0)
  best_single_val <- if (length(best_single_idx)) x$v[best_single_idx] else 0

  if (best_single_val > total_v) {
    list(value = as.numeric(best_single_val), elements = as.integer(best_single_idx))
  } else {
    list(value = as.numeric(total_v), elements = as.integer(sort(chosen)))
  }
}
