test_that("raw_score_counts() matches a grouped count", {
  set.seed(1213)
  post <- tidyr::expand_grid(.draw = c(3L, 7L, 9L), resp = 1:6, item = 1:4)
  post$value <- rbinom(nrow(post), 1, 0.6)
  # respondent 5 has no observed responses
  post <- post[post$resp != 5, ]

  counts <- raw_score_counts(
    resp = post$resp,
    draw = post$.draw,
    score = post$value,
    max_score = 4
  )

  expected <- post |>
    dplyr::summarize(raw_score = sum(.data$value), .by = c(".draw", "resp")) |>
    dplyr::count(.data$.draw, .data$raw_score) |>
    dplyr::mutate(raw_score = as.double(.data$raw_score)) |>
    tidyr::complete(
      .data$.draw,
      raw_score = as.double(0:4),
      fill = list(n = 0L)
    )

  expect_equal(nrow(counts), 3 * 5)
  expect_equal(
    dplyr::arrange(counts, .data$.draw, .data$raw_score),
    dplyr::arrange(expected, .data$.draw, .data$raw_score),
    ignore_attr = TRUE
  )
  expect_equal(sum(counts$n), 3 * 5)
})

test_that("which_max_random() returns the exact maximum", {
  x <- rbind(
    c(0.1, 0.7, 0.2),
    c(0.5, 0.2, 0.3),
    c(0.3, 0.3 + 1e-7, 0.4 - 1e-7)
  )
  expect_identical(which_max_random(x), c(2L, 1L, 3L))
})

test_that("which_max_random() breaks exact ties at random", {
  x <- rbind(
    c(0.4, 0.4, 0.2),
    c(0.1, 0.9, 0.0),
    c(0.25, 0.25, 0.25, 0.25)[1:3]
  )

  res <- withr::with_seed(9876, replicate(200, which_max_random(x)))

  expect_true(all(res[1, ] %in% c(1L, 2L)))
  expect_setequal(unique(res[1, ]), c(1L, 2L))
  expect_true(all(res[2, ] == 2L))
  expect_setequal(unique(res[3, ]), c(1L, 2L, 3L))
})
