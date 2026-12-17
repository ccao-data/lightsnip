surrogate_test_data <- function() {
  x <- seq(-2, 2, length.out = 120)
  data.frame(x = x, z = sin(x), y = 12 + x / 2 + cos(3 * x) / 10)
}

test_that("Surrogate derivatives match weighted squared error", {
  y <- as.numeric(1:20)
  p <- y + seq(-1, 1, length.out = length(y))
  d <- lightgbm::lgb.Dataset(
    matrix(seq_len(40), ncol = 2),
    label = y,
    params = list(min_data_in_bin = 1L, min_data_in_leaf = 1L)
  )
  lightgbm::lgb.Dataset.construct(d)
  rho <- 0.5
  w <- 1 + rho * (y - mean(y))^2
  out <- make_objective_mse_cov_surrogate(rho, mean(y))(p, d)
  expect_equal(out$grad, 2 * w * (p - y))
  expect_equal(out$hess, 2 * w)
  expect_equal(
    make_objective_mse_cov_surrogate(0, mean(y))(p, d),
    make_objective_mse_cov(0, mean(y))(p, d),
    tolerance = 0
  )
})

test_that("Surrogate rejects invalid parameters and unsupported weights", {
  for (rho in list(-1, Inf, NA_real_, NULL, c(1, 2))) {
    expect_error(make_objective_mse_cov_surrogate(rho, 0), "`rho` must be")
  }
  for (y_mean in list(Inf, NA_real_, NULL, c(1, 2))) {
    expect_error(
      make_objective_mse_cov_surrogate(1, y_mean),
      "`y_mean` must be"
    )
  }
  d <- surrogate_test_data()
  expect_error(
    train_lightgbm(
      d[c("x", "z")],
      d$y,
      objective = "mse_cov_surrogate"
    ),
    "mse_cov_surrogate.*mse_cov_rho"
  )
  expect_error(
    train_lightgbm(
      d[c("x", "z")],
      d$y,
      objective = "mse_cov_surrogate",
      mse_cov_rho = 1,
      weight = rep(1, nrow(d))
    ),
    "case weights"
  )
})

fit_surrogate_test <- function(data, objective, rho, validation = 0) {
  spec <- parsnip::boost_tree(trees = 20, stop_iter = 3)
  spec <- parsnip::set_mode(spec, "regression")
  spec <- parsnip::set_engine(spec, "lightgbm",
    objective = objective, mse_cov_rho = rho, validation = validation,
    sample_type = "recent", metric = "rmse", num_threads = 1L,
    min_data_in_leaf = 3L, deterministic = TRUE, force_col_wise = TRUE,
    learning_rate = 0.2, verbose = -1L
  )
  parsnip::fit(spec, y ~ x + z, data = data)
}

test_that("Surrogate and Direct share a zero-penalty fit", {
  d <- surrogate_test_data()
  direct <- fit_surrogate_test(d, "mse_cov", 0)
  surrogate <- fit_surrogate_test(d, "mse_cov_surrogate", 0)
  expect_equal(predict(direct, new_data = d),
    predict(surrogate, new_data = d),
    tolerance = 1e-12
  )
})

test_that("Surrogate works through parsnip with early stopping and saving", {
  d <- surrogate_test_data()
  fit <- fit_surrogate_test(d, "mse_cov_surrogate", 0.5, validation = 0.2)
  p <- predict(fit, new_data = d)$.pred
  expect_length(p, nrow(d))
  expect_true(all(is.finite(p)))
  expect_gt(stats::sd(p), 0)
  baseline <- fit_surrogate_test(d, "mse_cov_surrogate", 0, validation = 0.2)
  expect_gt(max(abs(p - predict(baseline, new_data = d)$.pred)), 1e-8)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  lightgbm::lgb.save(fit$fit, path)
  restored <- lightgbm::lgb.load(path)
  restored_pred <- stats::predict(
    restored,
    as.matrix(d[c("x", "z")]),
    type = "raw"
  )
  expect_equal(
    as.numeric(restored_pred),
    p,
    tolerance = 1e-10
  )
})
