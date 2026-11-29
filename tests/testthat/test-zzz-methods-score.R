test_that("returned predictions have correct dimensions and names", {
  num_att <- length(rstn_dina@model_spec@qmatrix_meta$attribute_names)
  prof_labs <- profile_labels(num_att)

  mod_preds <- score(rstn_dina, summary = FALSE)
  expect_equal(
    names(mod_preds),
    c("class_probabilities", "attribute_probabilities")
  )
  expect_equal(
    colnames(mod_preds$class_probabilities),
    c("resp_id", prof_labs$class)
  )
  expect_equal(
    colnames(mod_preds$attribute_probabilities),
    c("resp_id", paste0("att", seq_len(num_att)))
  )
  expect_equal(nrow(mod_preds$class_probabilities), nrow(dina_data))
  expect_equal(nrow(mod_preds$attribute_probabilities), nrow(dina_data))
  expect_equal(
    mod_preds$class_probabilities$resp_id,
    as.character(dina_data$resp_id)
  )
  expect_equal(
    mod_preds$attribute_probabilities$resp_id,
    as.character(dina_data$resp_id)
  )

  mod_preds <- score(rstn_dina, summary = TRUE)
  expect_equal(
    names(mod_preds),
    c("class_probabilities", "attribute_probabilities")
  )
  expect_equal(
    colnames(mod_preds$class_probabilities),
    c("resp_id", "class", "probability")
  )
  expect_equal(
    colnames(mod_preds$attribute_probabilities),
    c("resp_id", "attribute", "probability")
  )
  expect_equal(
    nrow(mod_preds$class_probabilities),
    nrow(dina_data) * (2^num_att)
  )
  expect_equal(
    nrow(mod_preds$attribute_probabilities),
    nrow(dina_data) * num_att
  )
  expect_equal(
    mod_preds$class_probabilities$resp_id,
    rep(as.character(dina_data$resp_id), each = 2^num_att)
  )
  expect_equal(
    mod_preds$attribute_probabilities$resp_id,
    rep(as.character(dina_data$resp_id), each = num_att)
  )

  expect_true(all(mod_preds$class_probabilities$class %in% prof_labs$class))
  expect_true(all(
    mod_preds$attribute_probabilities$attribute %in%
      paste0("att", seq_len(num_att))
  ))
})

test_that("dina probabilities are accurate", {
  dina_preds <- score(rstn_dina, summary = TRUE)

  # extract works
  expect_equal(rstn_dina@respondent_estimates, list())

  rstn_dina <- add_respondent_estimates(rstn_dina)
  expect_equal(rstn_dina@respondent_estimates, dina_preds)

  expect_equal(
    measr_extract(rstn_dina, "class_prob"),
    dina_preds$class_probabilities |>
      dplyr::select("resp_id", "class", "probability") |>
      tidyr::pivot_wider(names_from = "class", values_from = "probability")
  )
  expect_equal(
    measr_extract(rstn_dina, "attribute_prob"),
    dina_preds$attribute_prob |>
      dplyr::select("resp_id", "attribute", "probability") |>
      tidyr::pivot_wider(names_from = "attribute", values_from = "probability")
  )

  check_dina_predict <- score(rstn_dina)
  expect_equal(check_dina_predict, rstn_dina@respondent_estimates)

  prof_labs <- profile_labels(
    length(rstn_dina@model_spec@qmatrix_meta$attribute_names)
  )

  measr_class <- dina_preds$class_probabilities |>
    dplyr::select("resp_id", "class", "probability") |>
    dplyr::mutate(resp_id = as.integer(as.character(.data$resp_id)))

  class_diff <- true_profiles |>
    tibble::rowid_to_column(var = "resp_id") |>
    dplyr::mutate(
      profile = paste0(
        "[",
        .data$att1,
        ",",
        .data$att2,
        ",",
        .data$att3,
        ",",
        .data$att4,
        "]"
      ),
      true = 1
    ) |>
    dplyr::select("resp_id", "profile", "true") |>
    dplyr::right_join(measr_class, by = c("resp_id", "profile" = "class")) |>
    dplyr::mutate(
      true = tidyr::replace_na(.data$true, 0),
      diff = .data$true - .data$probability
    )

  expect_lt(abs(mean(class_diff$diff)), .03)
  expect_lt(abs(median(class_diff$diff)), .03)

  measr_attr <- dina_preds$attribute_probabilities |>
    dplyr::mutate(resp_id = as.integer(as.character(.data$resp_id)))

  attr_diff <- true_profiles |>
    tibble::rowid_to_column(var = "resp_id") |>
    tidyr::pivot_longer(
      cols = -"resp_id",
      names_to = "attribute",
      values_to = "true"
    ) |>
    dplyr::left_join(measr_attr, by = c("resp_id", "attribute")) |>
    dplyr::mutate(diff = .data$true - .data$probability)

  expect_lt(abs(mean(attr_diff$diff)), .03)
  expect_lt(abs(median(attr_diff$diff)), .03)
})

test_that("score new data", {
  newdata_10 <- dplyr::slice_sample(dina_data, n = 10) |>
    dplyr::mutate(id = paste0("nd_", seq_len(dplyr::n()))) |>
    dplyr::select("id", dplyr::starts_with("item_"))

  mod_preds <- score(
    rstn_dina,
    newdata = newdata_10,
    identifier = "id",
    summary = FALSE
  )

  expect_equal(nrow(newdata_10), nrow(mod_preds$class_probabilities))
  expect_equal(nrow(newdata_10), nrow(mod_preds$attribute_probabilities))
  expect_equal(mod_preds$class_probabilities$id, newdata_10$id)
  expect_equal(mod_preds$attribute_probabilities$id, newdata_10$id)
})

test_that("score new data", {
  newdata_10 <- dplyr::slice_sample(dina_data, n = 10) |>
    dplyr::mutate(id = paste0("nd_", seq_len(dplyr::n()))) |>
    dplyr::select("id", dplyr::starts_with("item_"))

  mod_preds <- score(
    rstn_dina,
    newdata = newdata_10,
    identifier = "id",
    summary = FALSE
  )

  expect_equal(nrow(newdata_10), nrow(mod_preds$class_probabilities))
  expect_equal(nrow(newdata_10), nrow(mod_preds$attribute_probabilities))
  expect_equal(mod_preds$class_probabilities$id, newdata_10$id)
  expect_equal(mod_preds$attribute_probabilities$id, newdata_10$id)
})

test_that("score 1 row", {
  newdata_1 <- dplyr::slice_sample(dina_data, n = 1) |>
    dplyr::mutate(
      person = dcmdata::generate_ids(n = 1, character = 5, prop_numeric = .5)
    ) |>
    dplyr::select("person", dplyr::starts_with("item_"))

  mod_preds <- score(
    rstn_dina,
    newdata = newdata_1,
    identifier = "person",
    summary = FALSE
  )

  expect_equal(nrow(newdata_1), nrow(mod_preds$class_probabilities))
  expect_equal(nrow(newdata_1), nrow(mod_preds$attribute_probabilities))
  expect_equal(
    mod_preds$class_probabilities$person,
    as.character(newdata_1$person)
  )
  expect_equal(
    mod_preds$attribute_probabilities$person,
    as.character(newdata_1$person)
  )
})

test_that("score new data ignores cached respondent estimates", {
  mod <- add_respondent_estimates(rstn_dina)

  newdata_10 <- dplyr::slice_sample(dina_data, n = 10) |>
    dplyr::mutate(id = paste0("nd_", seq_len(dplyr::n()))) |>
    dplyr::select("id", dplyr::starts_with("item_"))

  mod_preds <- score(
    mod,
    newdata = newdata_10,
    identifier = "id",
    summary = TRUE
  )

  num_att <- length(mod@model_spec@qmatrix_meta$attribute_names)
  expect_equal(
    colnames(mod_preds$class_probabilities),
    c("id", "class", "probability")
  )
  expect_equal(
    colnames(mod_preds$attribute_probabilities),
    c("id", "attribute", "probability")
  )
  expect_equal(
    nrow(mod_preds$class_probabilities),
    nrow(newdata_10) * 2^num_att
  )
  expect_equal(
    nrow(mod_preds$attribute_probabilities),
    nrow(newdata_10) * num_att
  )
  expect_equal(
    mod_preds$class_probabilities$id,
    rep(newdata_10$id, each = 2^num_att)
  )
  expect_equal(
    mod_preds$attribute_probabilities$id,
    rep(newdata_10$id, each = num_att)
  )
})

test_that("stored optim estimates do not check probs", {
  mod <- add_respondent_estimates(rstn_dina)

  expect_no_warning(preds <- score(mod, probs = c(0.1, 0.9)))
  expect_identical(preds, mod@respondent_estimates)
  expect_no_warning(
    same <- add_respondent_estimates(mod, probs = c(0.1, 0.9))
  )
  expect_identical(same, mod)
})
