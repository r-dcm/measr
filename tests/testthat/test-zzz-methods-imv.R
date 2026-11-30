# imv values -------------------------------------------------------------------
test_that("imv matches the reference toy example", {
  # toy example from Domingue et al. (2025), Supporting Information S1-II.1
  x <- c(
    0, 0, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1, 1,
    0, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1,
    1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1
  )
  p0 <- rep(0.55, 40)
  p1 <- c(rep(0.5, 20), rep(0.9, 20))

  expect_equal(imv_value(x, p0, p1), 0.237229, tolerance = 1e-6)
})

test_that("imv coins are bounded", {
  expect_equal(imv_coin(log(0.5)), 0.5)
  expect_equal(imv_coin(log(0.4)), 0.5)
  expect_equal(imv_coin(0), 1 - 1e-12)

  # round trip
  for (w in c(0.55, 0.7, 0.9, 0.99)) {
    expect_equal(imv_coin(coin_entropy(w)), w, tolerance = 1e-8)
  }
})

test_that("imv is zero for identical predictions and not symmetric", {
  y <- c(1, 1, 0, 1, 0, 1, 1, 0)
  p0 <- rep(mean(y), length(y))
  p1 <- c(0.8, 0.7, 0.3, 0.9, 0.2, 0.6, 0.7, 0.4)

  expect_equal(imv_value(y, p0, p0), 0)
  expect_gt(imv_value(y, p0, p1), 0)
  expect_lt(imv_value(y, p1, p0), 0)
  expect_false(isTRUE(all.equal(
    imv_value(y, p0, p1),
    -imv_value(y, p1, p0)
  )))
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
    expect_true(all(tabulate(resp[train], nlevels(clean_data$resp_id)) > 0))
    expect_true(all(tabulate(item[train], nlevels(clean_data$item_id)) > 0))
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
  sparse <- sparse[sparse$item_id != "item_20" | seq_len(nrow(sparse)) %in%
    keep_item, ]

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
  too_sparse <- sparse[!(sparse$item_id == "item_20") |
    seq_len(nrow(sparse)) == keep_item[1], ]
  expect_snapshot(error = TRUE, imv_folds(too_sparse, k = 3, seed = 1))
})
