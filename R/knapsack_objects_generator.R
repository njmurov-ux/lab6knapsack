#' Knapsack objects generator
#'
#' @param n number of objects to generate
#' @returns test dataframe for knapsack problem
#' @export
generate_knapsack_objects <- function(n=2000) {
  suppressWarnings(RNGversion(min(as.character(getRversion()),"3.5.3")))
  set.seed(42, kind = "Mersenne-Twister", normal.kind = "Inversion")
  knapsack_objects <- data.frame(w = sample(1:4000, size = n, replace = TRUE),
                                 v = runif(n = n, 0, 10000))
}
