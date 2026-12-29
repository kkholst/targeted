library("tinytest")

test_softmax <- function() {
  X <- cbind(1, 1)
  expect_equivalent(softmax(X, ref = FALSE), cbind(.5, .5))

  X <- rnorm(10)
  expect_equivalent(softmax(X), lava::expit(X))

  X <- cbind(1, 2, 3)
  expect_equivalent(softmax(X), exp(cbind(0, X)) / sum(exp(c(0, X))))
}
test_softmax()

test_nondom <- function() {
  x <- rbind(
    c(1.0, 0.5),
    c(0.0, 1.0),
    c(1.0, 0.0),
    c(0.5, 1.0),
    c(1.0, 1.0),
    c(0.8, 0.8)
  )
  y <- nondom(x)

  res <- apply(y, 1, identity, simplify = FALSE)
  true <- list(c(0, 1), c(0.8, 0.8), c(1, 0))
  expect_true(nrow(y) == 3)
  expect_true(length(setdiff(res, true)) == 0)
  expect_true(length(setdiff(true, res)) == 0)

  # Edge cases: vector, 1D matrix, empty matrix, single row, duplicates
  expect_equal(nondom(c(3, -1, 2, -1)), -1)
  expect_equal(nondom(matrix(c(3, -1, 2, -1), ncol = 1)), matrix(-1, 1, 1))
  expect_equal(dim(nondom(matrix(numeric(0), nrow = 0, ncol = 3))), c(0L, 3L))
  expect_equal(nondom(matrix(c(1, 2, 3), nrow = 1)), matrix(c(1, 2, 3), 1, 3))
  expect_equal(
    nondom(matrix(rep(c(1, 2, 3), each = 4), nrow = 4)),
    matrix(c(1, 2, 3), nrow = 1)
  )

  # Brute-force oracle comparison across 2D-5D with continuous and tied inputs
  brute_nondom <- function(m) {
    u <- unique(m)
    n <- nrow(u)
    keep <- rep(TRUE, n)
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (i != j && all(u[j, ] <= u[i, ]) && any(u[j, ] < u[i, ])) {
          keep[i] <- FALSE
          break
        }
      }
    }
    out <- u[keep, , drop = FALSE]
    out[do.call(order, as.data.frame(out)), , drop = FALSE]
  }

  set.seed(42)
  for (d in 2:5) {
    xc <- matrix(rnorm(80 * d), nrow = 80, ncol = d)
    yc <- nondom(xc)
    yc <- yc[do.call(order, as.data.frame(yc)), , drop = FALSE]
    expect_equal(yc, brute_nondom(xc))

    xd <- matrix(
      sample(as.numeric(-2:2), 100 * d, replace = TRUE),
      nrow = 100, ncol = d
    )
    yd <- nondom(xd)
    yd <- yd[do.call(order, as.data.frame(yd)), , drop = FALSE]
    expect_equal(yd, brute_nondom(xd))
  }
}
test_nondom()

test_add_dots <- function() {
  add_dots <- targeted:::add_dots
  foo <- function(x) x
  foo_dots <- add_dots(foo)
  expect_equal(foo(1), foo_dots(1))
  expect_error(foo(x = 1, b = 2))
  expect_equal(foo_dots(x = 1, b = 2), foo(x = 1))
}
test_add_dots()
