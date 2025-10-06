# Helper: skip fast=TRUE tests if the Rcpp backend is missing
skip_if_no_greedy_cpp <- function() {
  if (!exists("greedy_knapsack_cpp", mode = "function")) {
    testthat::skip("Rcpp backend greedy_knapsack_cpp not available")
  }
}

run_both <- function(code) {
  parent <- parent.frame()

  # slow path
  assign("fast", FALSE, envir = parent)
  force(code)

  # fast path
  assign("fast", TRUE, envir = parent)
  skip_if_no_greedy_cpp()
  force(code)
}

expect_knapsack_equal <- function(obj, value, elements) {
  expect_type(obj, "list")                                 # structure [web:154]
  expect_true(all(c("value", "elements") %in% names(obj))) # fields present [web:154]
  expect_equal(obj$value, value)                           # total value [web:154]
  expect_identical(obj$elements, elements)                 # exact indices [web:154]
}

test_that("empty data yields zero", {
  x <- data.frame(v = numeric(0), w = numeric(0))
  run_both({
    res <- greedy_knapsack(x, W = 10, fast = fast)
    expect_knapsack_equal(res, value = 0, elements = integer(0))  # empty case [web:154]
  })
})

test_that("single item feasible/infeasible", {
  x <- data.frame(v = 5, w = 3)
  run_both({
    expect_knapsack_equal(greedy_knapsack(x, W = 3, fast = fast), value = 5, elements = 1L)     # fits [web:154]
    expect_knapsack_equal(greedy_knapsack(x, W = 2, fast = fast), value = 0, elements = integer(0)) # doesn't fit [web:154]
  })
})

test_that("ratio greedy picks highest density first", {
  # Item 1: v/w = 10/2 = 5; Item 2: 9/2 = 4.5; Item 3: 6/4 = 1.5
  x <- data.frame(v = c(10, 9, 6), w = c(2, 2, 4))
  run_both({
    # W=4 -> greedy should take 1 and 2 (both fit), total value 19
    res <- greedy_knapsack(x, W = 4, fast = fast)
    expect_knapsack_equal(res, value = 19, elements = c(1L, 2L))  # ratio order respected [web:103]
  })
})

test_that("best single item beats greedy set when appropriate", {
  # Greedy by ratio would pick item 1 (ratio 5) and then cannot fit any other;
  # best single (item 2) has larger value.
  x <- data.frame(
    v = c(10, 15),
    w = c(2, 3)   # ratios: 5 and 5; tie -> original order: 1 then 2
  )
  run_both({
    res <- greedy_knapsack(x, W = 3, fast = fast)
    # Greedy-by-ratio set is {1} with value 10; best single is {2} with value 15 -> should choose {2}
    expect_knapsack_equal(res, value = 15, elements = 2L)  # 1/2-approx choice [web:107]
  })
})

test_that("capacity boundary exact fit", {
  x <- data.frame(v = c(6, 5, 4), w = c(3, 2, 2))
  run_both({
    # Ratios: 2.0, 2.5, 2.0 -> order: 2,1,3. W=5 picks 2 (w=2), then 1 (w=3) total 5 => {2,1}, value 11
    res <- greedy_knapsack(x, W = 5, fast = fast)
    expect_knapsack_equal(res, value = 11, elements = c(1L, 2L))  # sorted indices ascending in output [web:103]
  })
})

test_that("input validation mirrors brute-force", {
  run_both({
    expect_error(greedy_knapsack(list(v = 1, w = 1), W = 10, fast = fast), "data.frame")  # type [web:77]
    x_bad_names <- data.frame(a = 1, b = 2)
    expect_error(greedy_knapsack(x_bad_names, W = 10, fast = fast), "columns 'v' and 'w'") # names [web:77]
    x_nonnum1 <- data.frame(v = "a", w = 1)
    x_nonnum2 <- data.frame(v = 1, w = "b")
    expect_error(greedy_knapsack(x_nonnum1, W = 10, fast = fast), "numeric")              # numeric [web:77]
    expect_error(greedy_knapsack(x_nonnum2, W = 10, fast = fast), "numeric")              # numeric [web:77]
    x_nonfinite1 <- data.frame(v = c(1, Inf), w = c(1, 1))
    x_nonfinite2 <- data.frame(v = c(1, 2), w = c(1, NaN))
    expect_error(greedy_knapsack(x_nonfinite1, W = 10, fast = fast), "finite")            # finite [web:77]
    expect_error(greedy_knapsack(x_nonfinite2, W = 10, fast = fast), "finite")            # finite [web:77]
    x_nonpos1 <- data.frame(v = c(0.5, -1), w = c(1, 2))
    x_nonpos2 <- data.frame(v = c(1, 2), w = c(0, 3))
    expect_error(greedy_knapsack(x_nonpos1, W = 10, fast = fast), "strictly positive")    # positive [web:77]
    expect_error(greedy_knapsack(x_nonpos2, W = 10, fast = fast), "strictly positive")    # positive [web:77]
    x_ok <- data.frame(v = c(1, 2), w = c(1, 2))
    expect_error(greedy_knapsack(x_ok, W = c(1, 2), fast = fast), "positive, finite number") # scalar W [web:77]
    expect_error(greedy_knapsack(x_ok, W = NA_real_, fast = fast), "positive, finite number") # NA W [web:77]
    expect_error(greedy_knapsack(x_ok, W = Inf, fast = fast), "positive, finite number")      # Inf W [web:77]
    expect_error(greedy_knapsack(x_ok, W = 0, fast = fast), "positive, finite number")        # non-positive W [web:77]
    expect_error(greedy_knapsack(x_ok, W = -5, fast = fast), "positive, finite number")       # negative W [web:77]
    expect_error(greedy_knapsack(x_ok, W = 1, fast = NA), "fast must be a single logical")    # fast must be logical [web:77]
  })
})

test_that("deterministic element order in output", {
  # Ensure output 'elements' are sorted ascending to be deterministic
  x <- data.frame(v = c(6, 5, 4), w = c(3, 2, 2))  # from earlier test
  run_both({
    res <- greedy_knapsack(x, W = 5, fast = fast)
    expect_identical(res$elements, sort(res$elements))  # sorted indices [web:154]
  })
})
