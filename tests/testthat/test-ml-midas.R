# Lag-polynomial (Legendre) features for machine learning, quantile forest
# intervals and stacked combinations.

test_that("the shifted Legendre basis has the textbook polynomials", {
  B <- legendre_basis(6, 3)
  x <- 2 * seq(0, 1, length.out = 6) - 1
  expect_equal(dim(B), c(6L, 4L))
  expect_equal(colnames(B), paste0("P", 0:3))
  expect_equal(B[, "P0"], rep(1, 6))
  expect_equal(B[, "P1"], x)
  expect_equal(B[, "P2"], (3 * x^2 - 1) / 2)
  expect_equal(B[, "P3"], (5 * x^3 - 3 * x) / 2)
  expect_equal(unname(legendre_basis(4, 0)[, 1]), rep(1, 4))
})

test_that("lags are replaced by their Legendre projections", {
  fx <- ml_features(sim_v, quarter_start(sim_target), c("x1", "x2"), 6)
  P <- project_lags(fx$X, c("x1", "x2"), 6, 2)
  expect_equal(ncol(P), 1L + 2L * 3L)
  expect_equal(colnames(P), c("y_lag", paste0(rep(c("x1", "x2"), each = 3), "_P", 0:2)))
  B <- legendre_basis(6, 2)
  expect_equal(unname(P[, "x2_P1"]), unname(as.numeric(fx$X[, paste0("x2_L", 0:5)] %*% B[, 2])))
  expect_equal(P[, "y_lag"], fx$X[, "y_lag"])
})

test_that("ml_model() checks and labels the Legendre option", {
  m <- ml_model(c("x1", "x2"), "xgb", basis = "legendre")
  expect_equal(m@n_lags, 6)
  expect_equal(m@degree, 2)
  expect_equal(m@name, "XGBoost (Legendre)")
  expect_equal(ml_model("x1", "lasso")@n_lags, 3)
  expect_equal(ml_model("x1", "sglasso", basis = "legendre")@basis, "none")
  expect_error(ml_model("x1", "rf", basis = "legendre", n_lags = 3, degree = 3), "smaller than")
  expect_error(ml_model("x1", "rf", basis = "legendre", degree = 1.5), "degree")
  expect_error(ml_model("x1", "rf", basis = "spline"))
})

test_that("every method nowcasts on Legendre features", {
  for (m in c("lasso", "rf", "xgb", "nn")) {
    pkg <- c(lasso = "glmnet", rf = "ranger", xgb = "xgboost", nn = "nnet")[[m]]
    if (!requireNamespace(pkg, quietly = TRUE)) next
    r <- nowcast(ml_model(c("x1", "x2", "x3"), m, basis = "legendre", hidden = 2), sim_v, sim_target)
    expect_true(is.finite(r@point), label = m)
  }
  skip_if_not_installed("ranger")
  r <- nowcast(ml_model(c("x1", "x2", "x3"), "rf", basis = "legendre"), sim_v, sim_target)
  expect_true(all(grepl("^y_lag$|_P[0-2]$", names(r@details$importance))))
})

test_that("the random forest gives a quantile-forest interval", {
  skip_if_not_installed("ranger")
  r <- nowcast(ml_model(c("x1", "x2", "x3"), "rf"), sim_v, sim_target)
  expect_true(is.finite(r@lower) && is.finite(r@upper))
  expect_lt(r@lower, r@upper)
  expect_equal(r@level, 0.68)
  set.seed(7)
  before <- .Random.seed
  r2 <- nowcast(ml_model(c("x1", "x2", "x3"), "rf"), sim_v, sim_target)
  expect_identical(.Random.seed, before)
  expect_equal(c(r@lower, r@upper), c(r2@lower, r2@upper))
  ev <- evaluate(ml_model(c("x1", "x2"), "rf"), sim, nowcast_schedule("2013Q1", "2014Q4"))
  a <- accuracy(ev)
  expect_true(all(is.finite(a$coverage)))
})

# Two artificial evaluations on one schedule: a precise model and a noisy one.
fake_evaluations <- function() {
  s <- nowcast_schedule("2008Q1", "2015Q2")
  set.seed(3)
  actual <- stats::rnorm(length(unique(s$target)))[match(s$target, unique(s$target))]
  mk <- function(name, nowcast) {
    methods::new("Evaluation", model = name, results = data.frame(
      s, model = name, nowcast = nowcast, lower = NA_real_, upper = NA_real_,
      actual = actual, error = nowcast - actual
    ))
  }
  list(
    good = mk("Good", actual + stats::rnorm(length(actual), sd = 0.1)),
    bad = mk("Bad", actual + stats::rnorm(length(actual), sd = 1))
  )
}

test_that("stacking learns weights from released targets only", {
  ev <- fake_evaluations()
  st <- combine_nowcasts(ev$good, ev$bad, method = "stack", shrink = 0)
  w <- attr(st@results, "weights")
  expect_equal(nrow(w), nrow(st@results))
  expect_true(all(abs(rowSums(w[, c("Good", "Bad")]) - 1) < 1e-8))
  expect_true(all(w[, c("Good", "Bad")] >= 0))
  expect_equal(unname(unlist(w[1L, c("Good", "Bad")])), c(0.5, 0.5))
  expect_gt(utils::tail(w$Good, 1L), 0.8)
  a <- accuracy(st, ev$good, ev$bad)
  expect_lt(mean(a$rmse[a$model == "Combination (stack)"]), mean(a$rmse[a$model == "Bad"]))
  # changing the outcome of the last target leaves earlier combinations unchanged
  ev2 <- ev
  last <- max(ev2$good@results$target)
  for (k in names(ev2)) ev2[[k]]@results$actual[ev2[[k]]@results$target == last] <- 99
  st2 <- combine_nowcasts(ev2$good, ev2$bad, method = "stack", shrink = 0)
  early <- st@results$target < last
  expect_equal(st2@results$nowcast[early], st@results$nowcast[early])
})

test_that("a large shrinkage gives the mean and bad input is refused", {
  ev <- fake_evaluations()
  st <- combine_nowcasts(ev$good, ev$bad, method = "stack", shrink = 1e8)
  mn <- combine_nowcasts(ev$good, ev$bad, method = "mean")
  expect_equal(st@results$nowcast, mn@results$nowcast, tolerance = 1e-4)
  expect_error(combine_nowcasts(ev$good, ev$bad, method = "stack", shrink = -1), class = "rinow_error_argument")
})
