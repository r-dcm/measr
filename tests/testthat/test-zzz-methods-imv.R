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
