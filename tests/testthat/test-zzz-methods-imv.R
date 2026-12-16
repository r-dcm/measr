# imv values -------------------------------------------------------------------
test_that("imv_binary() matches the imv reference implementation", {
  # toy example from Domingue et al. (2025), Supporting Information S1-II.1
  x <- c(0, 0, 1, 1, 0, rep(1, 4), 0, 1, 1, 1, 0, 1, 1, 1, 0, rep(1, 12), 0)
  x <- c(x, rep(1, 40 - length(x)))
  p0 <- rep(0.55, 40)
  p1 <- c(rep(0.5, 20), rep(0.9, 20))

  # reference values are from imv::imv.binary() (imv 0.3)
  expect_equal(imv_binary(x, p0, p1), 0.2372291318, tolerance = 1e-8)
  expect_equal(imv_binary(x, p1, p0), -0.1917422778, tolerance = 1e-8)
  expect_identical(imv_binary(x, p1, p1), 0)

  # predictions of exactly 0 and 1 (including wrong ones) are bounded
  p1_extreme <- p1
  p1_extreme[c(1, 2, 5)] <- 0
  p1_extreme[c(3, 4, 10)] <- 1
  expect_equal(imv_binary(x, p0, p1_extreme), 0.09088846674, tolerance = 1e-8)
})

test_that("row_log_sum_exp() is stable", {
  x <- matrix(c(-1, 0, 2, -3, 0.5, 1), nrow = 2)
  expect_equal(row_log_sum_exp(x), log(rowSums(exp(x))))

  big <- matrix(c(-1000, -1001, 1000, 999), nrow = 2, byrow = TRUE)
  expect_equal(row_log_sum_exp(big), c(-1000, 1000) + log1p(exp(-1)))

  expect_identical(row_log_sum_exp(matrix(-Inf, 1, 3)), -Inf)

  # rows with some or all values of `-Inf`, mixed with finite rows
  mixed <- matrix(
    c(-Inf, -Inf, -Inf, -Inf, 0, -2, 5, 5, 5),
    nrow = 3,
    byrow = TRUE
  )
  expect_equal(
    row_log_sum_exp(mixed),
    c(-Inf, log(exp(0) + exp(-2)), 5 + log(3))
  )

  # a single column returns the column
  expect_identical(
    row_log_sum_exp(matrix(c(-2, 0, -Inf), ncol = 1)),
    c(-2, 0, -Inf)
  )
})

# predictions ------------------------------------------------------------------
test_that("leave-one-response-out predictions match brute force scoring", {
  preds <- imv_predictions(rstn_dina, cv = "loro")
  expect_equal(nrow(preds), nrow(rstn_dina@data$clean_data))
  expect_named(
    preds,
    c("resp_id", "item_id", "score", "fold", "prob", "item_prob")
  )
  expect_true(all(preds$prob > 0 & preds$prob < 1))

  pi_mat <- get_draws(rstn_dina, vars = "pi") |>
    posterior::as_draws_rvars() |>
    _$pi |>
    posterior::E()

  check_rows <- c(1, 25, 333, 4999, 15000)
  for (n in check_rows) {
    resp <- as.character(preds$resp_id[n])
    item <- as.character(preds$item_id[n])
    resp_data <- dina_data[dina_data$resp_id == as.integer(resp), ]
    resp_data[[item]] <- NA_integer_

    class_probs <- score(
      rstn_dina,
      newdata = resp_data,
      identifier = "resp_id",
      summary = FALSE
    )$class_probabilities
    class_probs <- unlist(class_probs[1, -1])

    expect_equal(
      preds$prob[n],
      sum(class_probs * pi_mat[rstn_dina@data$item_names[[item]], ]),
      tolerance = 1e-6
    )
  }
})

test_that("leave-one-response-out item p-values exclude the response", {
  preds <- imv_predictions(rstn_dina, cv = "loro")
  clean <- rstn_dina@data$clean_data

  for (n in c(1, 2, 700, 12345)) {
    same_item <- clean$item_id == clean$item_id[n]
    same_item[n] <- FALSE
    expect_equal(preds$item_prob[n], mean(clean$score[same_item]))
  }
})

test_that("predictions work for new respondents", {
  holdout <- dina_data[1:50, ]
  holdout$item_3[1:10] <- NA

  preds <- imv_predictions(
    rstn_dina,
    newdata = holdout,
    identifier = "resp_id"
  )
  expect_equal(nrow(preds), (50 * 20) - 10)
  expect_true(all(preds$prob > 0 & preds$prob < 1))

  # baseline is the p-value from the estimation data
  item_pvals <- tapply(
    rstn_dina@data$clean_data$score,
    rstn_dina@data$clean_data$item_id,
    mean
  )
  expect_equal(
    preds$item_prob,
    as.vector(item_pvals[as.character(preds$item_id)])
  )

  # predictions for respondents in the estimation data match loro predictions
  loro <- imv_predictions(rstn_dina, cv = "loro")
  first <- dina_data[1:5, ]
  preds <- imv_predictions(rstn_dina, newdata = first, identifier = "resp_id")
  expect_equal(preds$prob, loro$prob[seq_len(nrow(preds))])
})

# k-fold -----------------------------------------------------------------------
expect_valid_folds <- function(fold, clean_data, k) {
  resp <- as.integer(clean_data$resp_id)
  item <- as.integer(clean_data$item_id)
  for (f in seq_len(k)) {
    train <- is.na(fold) | fold != f
    testthat::expect_true(
      all(tabulate(resp[train], nlevels(clean_data$resp_id)) > 0)
    )
    testthat::expect_true(
      all(tabulate(item[train], nlevels(clean_data$item_id)) > 0)
    )
  }
}

test_that("folds are stratified by respondent and item", {
  clean <- rstn_dina@data$clean_data
  fold <- imv_folds(clean, k = 5, seed = 1234)

  expect_type(fold, "integer")
  expect_length(fold, nrow(clean))
  expect_false(anyNA(fold))
  expect_valid_folds(fold, clean, k = 5)

  # complete data: each respondent and item is held out evenly across folds
  resp_tab <- table(clean$resp_id, fold)
  item_tab <- table(clean$item_id, fold)
  expect_true(all(resp_tab == 4))
  expect_true(all(item_tab == 150))

  # reproducible, and doesn't change the global seed
  set.seed(1)
  before <- runif(1)
  set.seed(1)
  expect_identical(imv_folds(clean, k = 5, seed = 1234), fold)
  expect_identical(runif(1), before)
  expect_false(identical(imv_folds(clean, k = 5, seed = 4321), fold))
})

test_that("folds are repaired for sparse respondents and items", {
  clean <- rstn_dina@data$clean_data

  # respondent with a single response, and an item with only 2 responses
  sparse <- clean[!(clean$resp_id == "1" & clean$item_id != "item_1"), ]
  keep_item <- which(sparse$item_id == "item_20")[1:2]
  sparse <- sparse[
    sparse$item_id != "item_20" |
      seq_len(nrow(sparse)) %in%
        keep_item,
  ]

  for (seed in 1:10) {
    fold <- suppressMessages(imv_folds(sparse, k = 3, seed = seed))
    expect_valid_folds(fold, sparse, k = 3)
    expect_true(is.na(fold[sparse$resp_id == "1"]))
  }
  expect_message(imv_folds(sparse, k = 3, seed = 1), "will not be predicted")

  # hand constructed repair: both responses to item 3 are in fold 1
  fold <- imv_fold_repair(
    fold = c(1L, 2L, 1L, 2L, 1L, 2L, 1L, 1L),
    resp = c(1L, 2L, 3L, 1L, 2L, 3L, 1L, 2L),
    item = c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L),
    k = 2
  )
  expect_identical(fold, c(1L, 2L, 1L, 2L, 1L, 2L, NA, NA))

  # items need at least 2 responses
  too_sparse <- sparse[
    !(sparse$item_id == "item_20") |
      seq_len(nrow(sparse)) == keep_item[1],
  ]
  expect_snapshot(error = TRUE, imv_folds(too_sparse, k = 3, seed = 1))
})

test_that("k-fold predictions refit the model to each fold", {
  skip_on_cran()

  refit_data <- list()
  real_estimate <- dcm_estimate
  local_mocked_bindings(
    dcm_estimate = function(dcm_spec, data, ...) {
      refit_data[[length(refit_data) + 1]] <<- data
      real_estimate(dcm_spec, data, ...)
    }
  )

  preds <- imv_predictions(
    rstn_dina,
    cv = "kfold",
    folds = 2,
    seed = 1,
    progress = FALSE,
    precompiled = stanmodels$test_dina,
    file = "should-not-be-used"
  )

  # one refit per fold, with every respondent and item in each training set
  expect_length(refit_data, 2)
  for (d in refit_data) {
    expect_equal(nrow(d), 750)
    expect_named(d, c("resp_id", paste0("item_", 1:20)))
    expect_true(all(colSums(!is.na(d[, -1])) > 0))
    expect_true(all(rowSums(!is.na(d[, -1])) > 0))
    expect_equal(sum(!is.na(d[, -1])), 15000 / 2)
  }
  expect_false(file.exists("should-not-be-used.rds"))

  clean <- rstn_dina@data$clean_data
  expect_equal(nrow(preds), nrow(clean))
  expect_equal(preds[, 1:3], clean, ignore_attr = TRUE)
  expect_identical(preds$fold, imv_folds(clean, k = 2, seed = 1))
  expect_true(all(preds$prob > 0 & preds$prob < 1))
  expect_equal(
    attr(preds, "settings"),
    list(cv = "kfold", folds = 2, seed = 1)
  )

  # item baseline is from the training folds
  for (n in c(1, 2, 999)) {
    train <- clean$item_id == clean$item_id[n] & preds$fold != preds$fold[n]
    expect_equal(preds$item_prob[n], mean(clean$score[train]))
  }

  # out-of-sample predictions are close to, but not the same as, in-sample
  loro <- imv_predictions(rstn_dina, cv = "loro")
  expect_gt(cor(preds$prob, loro$prob), 0.7)
  expect_false(isTRUE(all.equal(preds$prob, loro$prob)))
})

# imv --------------------------------------------------------------------------
out <- capture.output(
  suppressMessages(
    dino_on_dina <- dcm_estimate(
      dino_spec,
      data = dina_data,
      identifier = "resp_id",
      method = "optim",
      backend = "rstan",
      seed = 63277,
      precompiled = stanmodels$test_dina
    )
  )
)

test_that("imv compares models to each other and to item p-values", {
  res <- imv(rstn_dina, dino_on_dina)
  expect_s3_class(res, "tbl_df")
  expect_named(res, c("baseline", "enhanced", "imv"))
  expect_equal(res$baseline, c("item", "item", "rstn_dina"))
  expect_equal(res$enhanced, c("rstn_dina", "dino_on_dina", "dino_on_dina"))

  # data was generated from the dina model
  expect_true(all(res$imv[1:2] > 0))
  expect_lt(res$imv[3], 0)

  # values match a manual calculation
  dina_preds <- imv_predictions(rstn_dina, cv = "loro")
  dino_preds <- imv_predictions(dino_on_dina, cv = "loro")
  expect_equal(
    res$imv,
    c(
      imv_binary(dina_preds$score, dina_preds$item_prob, dina_preds$prob),
      imv_binary(dina_preds$score, dina_preds$item_prob, dino_preds$prob),
      imv_binary(dina_preds$score, dina_preds$prob, dino_preds$prob)
    )
  )

  # order matters
  swap <- imv(dino_on_dina, rstn_dina, null_model = NULL)
  expect_equal(nrow(swap), 1)
  expect_equal(swap$baseline, "dino_on_dina")
  expect_gt(swap$imv, 0)
  expect_false(isTRUE(all.equal(swap$imv, -res$imv[3])))

  # a single model is compared to item p-values
  single <- imv(rstn_dina, model_names = "dina")
  expect_equal(single$enhanced, "dina")
  expect_equal(single$imv, res$imv[1])
})

test_that("imv works with k-fold cross-validation", {
  skip_on_cran()

  res <- imv(
    rstn_dina,
    dino_on_dina,
    cv = "kfold",
    folds = 2,
    seed = 1,
    model_names = c("dina", "dino"),
    refit_args = list(precompiled = stanmodels$test_dina),
    progress = FALSE
  )
  expect_named(res, c("baseline", "enhanced", "imv", "imv_sd"))
  expect_equal(res$baseline, c("item", "item", "dina"))
  expect_gt(res$imv[1], 0)
  expect_lt(res$imv[3], 0)
  expect_true(all(res$imv_sd >= 0))
})

test_that("k-fold progress bar can be suppressed", {
  skip_on_cran()

  # count progress bars without printing them to the test output
  bars <- 0
  local_mocked_bindings(
    cli_progress_bar = function(...) bars <<- bars + 1,
    cli_progress_update = function(...) NULL,
    cli_progress_done = function(...) NULL,
    .package = "cli"
  )
  kfold_imv <- function(...) {
    imv(
      rstn_dina,
      cv = "kfold",
      folds = 2,
      seed = 1,
      refit_args = list(precompiled = stanmodels$test_dina),
      ...
    )
  }
  kfold_criterion <- function(...) {
    add_criterion(
      rstn_dina,
      criterion = "imv",
      cv = "kfold",
      folds = 2,
      seed = 1,
      refit_args = list(precompiled = stanmodels$test_dina),
      ...
    )
  }

  # progress bars are suppressed without changing the results
  quiet_imv <- kfold_imv(progress = FALSE)
  quiet_criterion <- kfold_criterion(progress = FALSE)
  expect_equal(bars, 0)

  # progress bars are displayed by default
  expect_equal(kfold_imv(), quiet_imv)
  expect_equal(bars, 1)
  expect_equal(kfold_criterion()@criteria$imv, quiet_criterion@criteria$imv)
  expect_equal(bars, 2)
})

test_that("imv works with new data", {
  res <- imv(
    rstn_dina,
    dino_on_dina,
    newdata = dina_data[1:100, ],
    identifier = "resp_id"
  )
  expect_named(res, c("baseline", "enhanced", "imv"))
  expect_equal(nrow(res), 3)
  expect_true(all(is.finite(res$imv)))
})

test_that("imv errors are informative", {
  expect_snapshot(error = TRUE, {
    imv(rstn_dina, rstn_dino)
    imv(rstn_dina, null_model = NULL)
    imv(rstn_dina, dino_on_dina, model_names = "dina")
    imv(rstn_dina, "dino")
    imv(rstn_dina, newdata = dina_data, cv = "kfold")
    imv(rstn_dina, null_model = "overall")
    imv(rstn_dina, cv = "kfold", folds = 1)
    imv(rstn_dina, cv = "kfold", refit_args = list(1))
    imv(rstn_dina, cv = "kfold", refit_args = list(seed = 1, data = dina_data))
    add_criterion(rstn_dina, "imv", cv = "kfold", refit_args = list(file = "f"))
    imv(rstn_dina, cv = "kfold", refit_args = list(progress = FALSE))
    imv(rstn_dina, progress = "no")
    add_criterion(rstn_dina, "imv", progress = NA)
  })
})

# add_criterion ----------------------------------------------------------------
test_that("imv predictions can be stored and reused", {
  cached_dina <- add_criterion(rstn_dina, criterion = "imv")
  cached_dino <- add_criterion(dino_on_dina, criterion = "imv")
  expect_named(cached_dina@criteria$imv, c("settings", "predictions"))
  expect_equal(
    cached_dina@criteria$imv$settings,
    list(cv = "loro", folds = NULL, seed = NULL)
  )
  expect_equal(
    cached_dina@criteria$imv$predictions,
    imv_predictions(rstn_dina, cv = "loro"),
    ignore_attr = TRUE
  )

  expected <- imv(rstn_dina, dino_on_dina, model_names = c("dina", "dino"))

  local_mocked_bindings(
    imv_predictions = function(...) stop("recomputed")
  )
  expect_equal(
    imv(cached_dina, cached_dino, model_names = c("dina", "dino")),
    expected
  )

  # different settings or force recalculate the predictions
  expect_error(imv(cached_dina, cached_dino, force = TRUE), "recomputed")
  expect_error(
    imv(cached_dina, cached_dino, cv = "kfold", folds = 2),
    "recomputed"
  )
  expect_error(
    imv(cached_dina, cached_dino, newdata = dina_data[1:10, ]),
    "recomputed"
  )

  # existing criteria aren't overwritten unless requested
  expect_identical(add_criterion(cached_dina, criterion = "imv"), cached_dina)
  expect_error(
    add_criterion(cached_dina, criterion = "imv", overwrite = TRUE),
    "recomputed"
  )
})

test_that("stored k-fold predictions are reused with the same seed", {
  skip_on_cran()

  kfold_args <- list(precompiled = stanmodels$test_dina)
  cached_dina <- add_criterion(
    rstn_dina,
    criterion = "imv",
    cv = "kfold",
    folds = 2,
    refit_args = kfold_args,
    progress = FALSE
  )
  seed <- cached_dina@criteria$imv$settings$seed
  expect_equal(cached_dina@criteria$imv$settings$cv, "kfold")
  expect_equal(cached_dina@criteria$imv$settings$folds, 2)
  expect_true(rlang::is_integerish(seed))

  # the stored seed is only reused for the same number of folds, and not when
  # predictions are recalculated
  expect_equal(
    cached_imv_seed(list(cached_dina), folds = 2, force = FALSE),
    seed
  )
  expect_null(cached_imv_seed(list(cached_dina), folds = 3, force = FALSE))
  expect_null(cached_imv_seed(list(cached_dina), folds = 2, force = TRUE))

  # the stored seed is used to refit other models with the same folds
  res <- imv(
    cached_dina,
    dino_on_dina,
    cv = "kfold",
    folds = 2,
    model_names = c("rstn_dina", "dino_on_dina"),
    refit_args = kfold_args,
    progress = FALSE
  )
  expected <- imv(
    rstn_dina,
    dino_on_dina,
    cv = "kfold",
    folds = 2,
    seed = seed,
    refit_args = kfold_args,
    progress = FALSE
  )
  expect_equal(res, expected)

  cached_dino <- add_criterion(
    dino_on_dina,
    criterion = "imv",
    cv = "kfold",
    folds = 2,
    seed = seed,
    refit_args = kfold_args,
    progress = FALSE
  )
  local_mocked_bindings(
    imv_predictions = function(...) stop("recomputed")
  )
  expect_equal(
    imv(cached_dina, cached_dino, cv = "kfold", folds = 2),
    imv(cached_dina, cached_dino, cv = "kfold", folds = 2, seed = seed)
  )
  expect_equal(
    imv(
      cached_dina,
      cached_dino,
      cv = "kfold",
      folds = 2,
      model_names = c("rstn_dina", "dino_on_dina")
    ),
    expected
  )
  expect_error(
    imv(cached_dina, cached_dino, cv = "kfold", folds = 3),
    "recomputed"
  )
})
