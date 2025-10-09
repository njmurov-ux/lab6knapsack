# A small helper to compare result lists strictly
expect_knapsack_equal <- function(obj, value, elements) {
  expect_type(obj, "list")                                   # structure [web:62]
  expect_true(all(c("value", "elements") %in% names(obj)))   # fields [web:62]
  expect_equal(obj$value, value)                              # numeric equality [web:62]
  expect_identical(obj$elements, elements)                    # exact indices [web:62]
}

test_that("returns zero for empty data", {
  x <- data.frame(v = numeric(0), w = numeric(0))
  res <- dynamic_knapsack(x, W = 10)
  expect_knapsack_equal(res, value = 0, elements = integer(0))
})

test_that("single item feasible/infeasible", {
  x <- data.frame(v = 5, w = 3)
  expect_knapsack_equal(dynamic_knapsack(x, W = 3), value = 5, elements = 1L)
  expect_knapsack_equal(dynamic_knapsack(x, W = 2), value = 0, elements = integer(0))
})

test_that("simple multiple items case", {
  x <- data.frame(v = c(6, 10, 12), w = c(1, 2, 3))
  res <- dynamic_knapsack(x, W = 5)
  expect_knapsack_equal(res, value = 22, elements = c(2L, 3L))
})

test_that("matches provided example subset behavior", {
  x <- data.frame(
    v = c(5000, 6000, 3000, 4000, 9000, 2000, 1500, 7770),
    w = c(2000, 2500, 1500, 1200, 1200, 800, 600, 2300)
  )
  res <- dynamic_knapsack(x[1:8, ], W = 3500)
  expect_knapsack_equal(res, value = 16770, elements = c(5L, 8L))
})

test_that("capacity just fits boundary", {
  x <- data.frame(v = c(5, 6), w = c(4, 6))
  res <- dynamic_knapsack(x, W = 10)
  expect_knapsack_equal(res, value = 11, elements = c(1L, 2L))
})

test_that("infeasible all items returns zero", {
  x <- data.frame(v = c(5, 6), w = c(4, 6))
  res <- dynamic_knapsack(x, W = 1)
  expect_knapsack_equal(res, value = 0, elements = integer(0))
})

test_that("input validation: wrong x type", {
  expect_error(dynamic_knapsack(list(v = 1, w = 1), W = 10), "data.frame")
})

test_that("input validation: missing columns", {
  x <- data.frame(a = 1, b = 2)
  expect_error(dynamic_knapsack(x, W = 10), "columns 'v' and 'w'")
})

test_that("input validation: non-numeric v/w", {
  x1 <- data.frame(v = "a", w = 1)
  x2 <- data.frame(v = 1, w = "b")
  expect_error(dynamic_knapsack(x1, W = 10), "numeric")
  expect_error(dynamic_knapsack(x2, W = 10), "numeric")
})

test_that("input validation: non-finite or non-positive v/w", {
  x1 <- data.frame(v = c(1, Inf), w = c(1, 1))
  x2 <- data.frame(v = c(1, 2), w = c(1, NaN))
  x3 <- data.frame(v = c(0.5, -1), w = c(1, 2))
  x4 <- data.frame(v = c(1, 2), w = c(0, 3))
  expect_error(dynamic_knapsack(x1, W = 10), "finite")
  expect_error(dynamic_knapsack(x2, W = 10), "finite")
  expect_error(dynamic_knapsack(x3, W = 10), "strictly positive")
  expect_error(dynamic_knapsack(x4, W = 10), "strictly positive")
})

test_that("input validation: W must be positive, finite scalar", {
  x_valid <- data.frame(v = c(1, 2), w = c(1, 2))
  expect_error(dynamic_knapsack(x_valid, W = c(1, 2)), "positive, finite number")
  expect_error(dynamic_knapsack(x_valid, W = NA_real_), "positive, finite number")
  expect_error(dynamic_knapsack(x_valid, W = Inf), "positive, finite number")
  expect_error(dynamic_knapsack(x_valid, W = 0), "positive, finite number")
  expect_error(dynamic_knapsack(x_valid, W = -5), "positive, finite number")
})
