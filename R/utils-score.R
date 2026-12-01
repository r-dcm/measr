profile_labels <- function(model_spec) {
  profiles <- create_profiles(model_spec)
  tibble::tibble(
    class_id = seq_len(nrow(profiles)),
    class = format_profiles(profiles)
  )
}

# Label each row of a data frame of attribute patterns, e.g., "[0,1,1]".
format_profiles <- function(profiles, sep = ",") {
  paste0("[", do.call(paste, c(unname(as.list(profiles)), sep = sep)), "]")
}

extract_class_probs <- function(model, gq) {
  draws <- posterior::as_draws_rvars(gq)

  draws$prob_resp_class |>
    tibble::as_tibble() |>
    dplyr::rename_with(
      ~ profile_labels(model_spec = model@model_spec)$class
    ) |>
    tibble::rowid_to_column(var = "resp_id")
}

extract_attr_probs <- function(model, gq) {
  draws <- posterior::as_draws_rvars(gq)

  draws$prob_resp_attr |>
    tibble::as_tibble() |>
    dplyr::rename_with(
      ~ names(model@model_spec@qmatrix_meta$attribute_names)
    ) |>
    tibble::rowid_to_column(var = "resp_id")
}

calculate_probs <- function(model, gq, resp_id, resp_names) {
  class_probs <- extract_class_probs(model, gq) |>
    dplyr::mutate(
      resp_id = names(resp_names)[.data$resp_id]
    ) |>
    dplyr::rename(!!resp_id := "resp_id")

  attr_probs <- extract_attr_probs(model, gq) |>
    dplyr::mutate(
      resp_id = names(resp_names)[.data$resp_id]
    ) |>
    dplyr::rename(!!resp_id := "resp_id")

  list(class_probabilities = class_probs, attribute_probabilities = attr_probs)
}

calculate_probs_no_summary <- function(res_list, method) {
  if (!S7::S7_inherits(method, optim)) {
    return(res_list)
  }

  lapply(res_list, function(.x) {
    dplyr::mutate(
      .x,
      dplyr::across(dplyr::where(posterior::is_rvar), posterior::E)
    )
  })
}

calculate_probs_summary <- function(res_list, probs, method, resp_id) {
  lapply(
    res_list,
    summarize_probs,
    probs = probs,
    method = method,
    id = resp_id
  )
}

summarize_probs <- function(res, probs, method, id) {
  summary_names <- colnames(res)[
    !grepl(glue::glue("{id}|chain|iteration|draw"), colnames(res))
  ]
  type <- dplyr::if_else(
    all(grepl("\\[[0-1,]+\\]", summary_names)),
    "class",
    "attribute"
  )

  res |>
    dplyr::mutate(dplyr::across(
      dplyr::where(posterior::is_rvar),
      ~ lapply(.x, summarize_rvar, probs = probs, method = method)
    )) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(summary_names),
      names_to = type,
      values_to = "summary"
    ) |>
    tidyr::unnest("summary")
}

summarize_rvar <- function(rv, probs, method) {
  if (S7::S7_inherits(method, optim)) {
    return(tibble::tibble(probability = posterior::E(rv)))
  }

  tibble::tibble(
    probability = posterior::E(rv),
    bounds = tibble::as_tibble_row(
      stats::quantile(rv, probs = probs, names = TRUE),
      .name_repair = ~ paste0(probs * 100, "%")
    )
  ) |>
    tidyr::unnest("bounds")
}

check_score_probs <- function(
  estimates,
  probs,
  method,
  hint,
  call = rlang::caller_env()
) {
  if (S7::S7_inherits(method, optim)) {
    return(invisible(TRUE))
  }

  stored <- grep(
    "%$",
    colnames(estimates$class_probabilities),
    value = TRUE
  )
  requested <- paste0(probs * 100, "%")
  if (identical(stored, requested)) {
    return(invisible(TRUE))
  }

  cli::cli_warn(
    c(
      "!" = paste(
        "The stored respondent estimates were calculated with different",
        "{.arg probs} than the ones requested."
      ),
      "i" = "Returning the stored results.",
      "i" = hint
    ),
    call = call
  )
  invisible(FALSE)
}
