benchmark <- function() {
  cat("1. Dynamic Knapsack (n = 100)\n")
  set.seed(123)
  x_dyn <- data.frame(
    v = sample(1:1000, 100, replace = TRUE),
    w = sample(1:500, 100, replace = TRUE)
  )
  W_dyn <- 2000

  time_dyn <- system.time({
    res_dyn <- dynamic_knapsack(x_dyn, W = W_dyn)
  })
  print(time_dyn)

  cat("\n2. Greedy Knapsack (n = 100,000)\n")
  set.seed(123)
  x_greedy <- data.frame(
    v = sample(1:100, 100000, replace = TRUE),
    w = sample(1:100, 100000, replace = TRUE)
  )
  W_greedy <- 100000

  time_greedy <- system.time({
    res_greedy <- greedy_knapsack(x_greedy, W = W_greedy)
  })
  print(time_greedy)

  cat("\n3. Brute Force Knapsack (n = 18)\n")
  set.seed(123)
  x_bf <- data.frame(
    v = sample(1:100, 18, replace = TRUE),
    w = sample(1:100, 18, replace = TRUE)
  )
  W_bf <- 1000

  time_bf <- system.time({
    res_bf <- brute_force_knapsack(x_bf, W = W_bf)
  })
  print(time_bf)
}
