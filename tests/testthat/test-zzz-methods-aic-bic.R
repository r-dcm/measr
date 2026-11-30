test_that("aic and bic work", {
  num_params <- 55
  n <- 750
  dina_log_lik <- -8167.130
  dino_log_lik <- -7884.196

  expect_equal(
    (-2 * dina_log_lik) + (2 * num_params),
    aic(rstn_dina),
    tolerance = 0.01
  )
  expect_equal(
    (-2 * dina_log_lik) + (log(n) * num_params),
    bic(rstn_dina),
    tolerance = 0.01
  )
  expect_equal(
    (-2 * dino_log_lik) + (2 * num_params),
    aic(rstn_dino),
    tolerance = 0.01
  )
  expect_equal(
    (-2 * dino_log_lik) + (log(n) * num_params),
    bic(rstn_dino),
    tolerance = 0.01
  )

  expect_equal(aic(rstn_dina), 16444.26, tolerance = 0.01)
  expect_equal(bic(rstn_dina), 16698.36, tolerance = 0.01)
  expect_equal(aic(rstn_dino), 15878.39, tolerance = 0.01)
  expect_equal(bic(rstn_dino), 16132.50, tolerance = 0.01)
})

test_that("aic and bic use the log-likelihood, not the log posterior", {
  num_params <- 55
  n <- 750
  dina_log_lik <- sum(loglik_array(rstn_dina))

  expect_equal(aic(rstn_dina), (-2 * dina_log_lik) + (2 * num_params))
  expect_equal(bic(rstn_dina), (-2 * dina_log_lik) + (log(n) * num_params))

  # the optimizer's objective is the log posterior, which includes the priors
  expect_false(isTRUE(all.equal(dina_log_lik, rstn_dina@model$value)))
})

test_that("aic and bic work with cmdstanr", {
  skip_if_not(identical(Sys.getenv("NOT_CRAN"), "true"), "No cmdstanr on CRAN")
  skip_if_not_installed("cmdstanr")

  out <- capture.output(
    suppressMessages(
      cmds_dina <- dcm_estimate(
        dina_spec,
        data = dina_data,
        identifier = "resp_id",
        method = "optim",
        backend = "cmdstanr",
        seed = 63277
      )
    )
  )

  num_params <- 55
  n <- 750
  dina_log_lik <- sum(loglik_array(cmds_dina))

  expect_equal(aic(cmds_dina), (-2 * dina_log_lik) + (2 * num_params))
  expect_equal(bic(cmds_dina), (-2 * dina_log_lik) + (log(n) * num_params))
  expect_equal(aic(cmds_dina), aic(rstn_dina), tolerance = 0.01)
  expect_equal(bic(cmds_dina), bic(rstn_dina), tolerance = 0.01)
})

test_that("store aic and bic", {
  # dina aic -------------------------------------------------------------------
  expect_true(rlang::is_empty(rstn_dina@criteria$aic))
  expect_true(rlang::is_empty(rstn_dina@criteria$bic))

  dina_aic <- add_criterion(rstn_dina, "aic")
  expect_false(rlang::is_empty(dina_aic@criteria$aic))
  expect_true(rlang::is_empty(dina_aic@criteria$bic))
  expect_identical(aic(rstn_dina), dina_aic@criteria$aic)
  expect_identical(aic(dina_aic), dina_aic@criteria$aic)
  expect_identical(measr_extract(dina_aic, "aic"), aic(rstn_dina))
  expect_identical(
    measr_extract(rstn_dina, "aic"),
    measr_extract(dina_aic, "aic")
  )

  # dino bic -------------------------------------------------------------------
  expect_true(rlang::is_empty(rstn_dino@criteria$aic))
  expect_true(rlang::is_empty(rstn_dino@criteria$bic))

  dino_bic <- add_criterion(rstn_dino, "bic")
  expect_false(rlang::is_empty(dino_bic@criteria$bic))
  expect_true(rlang::is_empty(dino_bic@criteria$aic))
  expect_identical(bic(rstn_dino), dino_bic@criteria$bic)
  expect_identical(bic(dino_bic), dino_bic@criteria$bic)
  expect_identical(measr_extract(dino_bic, "bic"), bic(rstn_dino))
  expect_identical(
    measr_extract(rstn_dino, "bic"),
    measr_extract(dino_bic, "bic")
  )

  dino_bic <- add_criterion(dino_bic, c("aic", "bic"), overwrite = TRUE)
  expect_false(rlang::is_empty(dino_bic@criteria$bic))
  expect_false(rlang::is_empty(dino_bic@criteria$aic))
  expect_identical(bic(rstn_dino), dino_bic@criteria$bic)
  expect_identical(bic(dino_bic), dino_bic@criteria$bic)
  expect_identical(aic(rstn_dino), dino_bic@criteria$aic)
  expect_identical(aic(dino_bic), dino_bic@criteria$aic)

  expect_equal(measr_extract(dino_bic, "aic"), 15878.39, tolerance = .0001)
  expect_equal(measr_extract(dino_bic, "bic"), 16132.50, tolerance = .0001)
})
