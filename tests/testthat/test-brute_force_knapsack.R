# A small helper to compare result lists strictly
expect_knapsack_equal <- function(obj, value, elements) {
  expect_type(obj, "list")                                   # structure [web:62]
  expect_true(all(c("value", "elements") %in% names(obj)))   # fields [web:62]
  expect_equal(obj$value, value)                              # numeric equality [web:62]
  expect_identical(obj$elements, elements)                    # exact indices [web:62]
}

test_that("returns zero for empty data", {
  x <- data.frame(v = numeric(0), w = numeric(0))
  res <- brute_force_knapsack(x, W = 10)
  expect_knapsack_equal(res, value = 0, elements = integer(0))  # exact empty case [web:62]
})

test_that("single item feasible/infeasible", {
  x <- data.frame(v = 5, w = 3)
  expect_knapsack_equal(brute_force_knapsack(x, W = 3), value = 5, elements = 1L)   # pick item [web:62]
  expect_knapsack_equal(brute_force_knapsack(x, W = 2), value = 0, elements = integer(0)) # skip item [web:62]
})

test_that("simple multiple items case", {
  x <- data.frame(
    v = c(6, 10, 12),
    w = c(1, 2, 3)
  )
  # Capacity 5: optimal is items 2 and 3 (value 22), weight 5 [web:18]
  res <- brute_force_knapsack(x, W = 5)
  expect_knapsack_equal(res, value = 22, elements = c(2L, 3L))  # exact indices [web:62]
})

test_that("matches provided example subset behavior", {
  # Construct a reproducible toy example akin to the prompt’s shape
  x <- data.frame(
    v = c(5000, 6000, 3000, 4000, 9000, 2000, 1500, 7770),
    w = c(2000, 2500, 1500, 1200, 1200, 800, 600, 2300)
  )
  res <- brute_force_knapsack(x[1:8, ], W = 3500)
  # Best is items 5 and 8 -> value 16770, indices c(5, 8) [web:18]
  expect_knapsack_equal(res, value = 16770, elements = c(5L, 8L))  # deterministic [web:62]
})

test_that("tie-break: same value, lower weight wins", {
  # A: {1,2} value 10, weight 6
  # B: {3}   value 10, weight 5 -> should win
  x <- data.frame(
    v = c(4, 6, 10),
    w = c(3, 3, 5)
  )
  res <- brute_force_knapsack(x, W = 6)
  expect_knapsack_equal(res, value = 10, elements = 3L)  # tie on value; weight decides [web:62]
})

test_that("tie-break: same value and weight, fewer items wins", {
  # A: {1,2} value 10, weight 6
  # B: {3}   value 10, weight 6 -> should win by fewer items
  x <- data.frame(
    v = c(4, 6, 10),
    w = c(3, 3, 6)
  )
  res <- brute_force_knapsack(x, W = 6)
  expect_knapsack_equal(res, value = 10, elements = 3L)  # tie on value+weight; count decides [web:62]
})

test_that("capacity just fits boundary", {
  x <- data.frame(v = c(5, 6), w = c(4, 6))
  # W=10 allows both; expect indices c(1,2) with value 11 [web:18]
  res <- brute_force_knapsack(x, W = 10)
  expect_knapsack_equal(res, value = 11, elements = c(1L, 2L))  # fits exactly [web:62]
})

test_that("infeasible all items returns zero", {
  x <- data.frame(v = c(5, 6), w = c(4, 6))
  res <- brute_force_knapsack(x, W = 1)
  expect_knapsack_equal(res, value = 0, elements = integer(0))  # no feasible subset [web:62]
})

test_that("input validation: wrong x type", {
  expect_error(brute_force_knapsack(list(v = 1, w = 1), W = 10), "data.frame")  # type check [web:60]
})

test_that("input validation: missing columns", {
  x <- data.frame(a = 1, b = 2)
  expect_error(brute_force_knapsack(x, W = 10), "columns 'v' and 'w'")  # names check [web:60]
})

test_that("input validation: non-numeric v/w", {
  x1 <- data.frame(v = "a", w = 1)
  x2 <- data.frame(v = 1, w = "b")
  expect_error(brute_force_knapsack(x1, W = 10), "numeric")  # numeric check [web:60]
  expect_error(brute_force_knapsack(x2, W = 10), "numeric")  # numeric check [web:60]
})

test_that("input validation: non-finite or non-positive", {
  x1 <- data.frame(v = c(1, Inf), w = c(1, 1))
  x2 <- data.frame(v = c(1, 2), w = c(1, NaN))
  x3 <- data.frame(v = c(0.5, -1), w = c(1, 2))
  x4 <- data.frame(v = c(1, 2), w = c(0, 3))
  expect_error(brute_force_knapsack(x1, W = 10), "finite")    # finite check [web:60]
  expect_error(brute_force_knapsack(x2, W = 10), "finite")    # finite check [web:60]
  expect_error(brute_force_knapsack(x3, W = 10), "strictly positive")  # positivity [web:60]
  expect_error(brute_force_knapsack(x4, W = 10), "strictly positive")  # positivity [web:60]
})

test_that("input validation: W must be positive, finite scalar", {
  x <- data.frame(v = c(1, 2), w = c(1, 2))
  expect_error(brute_force_knapsack(x, W = c(1, 2)), "positive, finite number")  # scalar [web:60]
  expect_error(brute_force_knapsack(x, W = NA_real_), "positive, finite number") # NA [web:60]
  expect_error(brute_force_knapsack(x, W = Inf), "positive, finite number")      # Inf [web:60]
  expect_error(brute_force_knapsack(x, W = 0), "positive, finite number")        # non-positive [web:60]
  expect_error(brute_force_knapsack(x, W = -5), "positive, finite number")       # negative [web:60]
})

test_that("n > 30 triggers infeasible error", {
  set.seed(1)
  x <- data.frame(v = runif(31, 1, 10), w = runif(31, 1, 10))
  expect_error(brute_force_knapsack(x, W = 100), "infeasible")  # guardrail [web:60]
})

test_that("deterministic tie handling with equal weights", {
  # Two combos with same value and same weight; prefer fewer items
  # A: indices 1+2, v=10, w=6
  # B: index 3,    v=10, w=6 (fewer items -> choose 3)
  x <- data.frame(
    v = c(4, 6, 10),
    w = c(3, 3, 6)
  )
  res <- brute_force_knapsack(x, W = 6)
  expect_knapsack_equal(res, value = 10, elements = 3L)  # fewer items tie-break [web:62]
})
