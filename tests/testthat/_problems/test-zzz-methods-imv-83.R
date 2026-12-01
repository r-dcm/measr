# Extracted from test-zzz-methods-imv.R:83

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "measr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
holdout <- dina_data[1:50, ]
holdout$item_3[1:10] <- NA
preds <- imv_predictions(
    rstn_dina,
    newdata = holdout,
    identifier = "resp_id"
  )
expect_equal(nrow(preds), (50 * 20) - 10)
expect_true(all(preds$prob > 0 & preds$prob < 1))
item_pvals <- tapply(
    rstn_dina@data$clean_data$score,
    rstn_dina@data$clean_data$item_id,
    mean
  )
expect_equal(
    preds$item_prob,
    as.vector(item_pvals[as.character(preds$item_id)])
  )
