K <- 5
indiv <- c(0.1, -0.2, 0.3, 0, 0.4)
total <- 1
w <- c(1, 2, 3, 1, 2)
b <- rep(1 / K, K)

test_that("quad and lasso solvers agree", {
  q <- gtop(indiv, total, w, 2, b, solver = "quad")
  l <- gtop(indiv, total, w, 2, b, solver = "lasso")
  expect_equal(as.numeric(q$preds_indiv[1:K]), as.numeric(l$preds_indiv),
               tolerance = 1e-5)
  expect_equal(as.numeric(q$solution), as.numeric(l$solution), tolerance = 1e-5)
})

test_that("gtop forecasts are coherent and respect bounds", {
  q <- gtop(indiv, total, w, 2, b)
  p <- as.numeric(q$preds_indiv)
  expect_equal(sum(p[1:K]), p[K + 1])
  expect_true(all(abs(p[1:K] - indiv) <= b + 1e-8))
})

test_that("hts forecasts are coherent", {
  r <- hts(indiv, total)
  expect_length(r, K + 1)
  expect_equal(sum(r[1:K]), r[K + 1])
})

test_that("proj matches hand computation and invalid input errors", {
  r <- proj(rep(0, K), 1, rep(1, K), 2)$preds
  expect_equal(r, rep(1 / 5.5, K))
  expect_error(gtop(indiv, total, w, 2, b, solver = "x"), "Invalid")
  expect_error(gtop(indiv, total, c(-1, w[-1]), 2, b), "positive")
})
