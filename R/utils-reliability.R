clean_predicted_probs <- function(x, resp_id) {
  x |>
    dplyr::mutate(dplyr::across(dplyr::where(posterior::is_rvar), E)) |>
    dplyr::arrange(!!resp_id) |>
    dplyr::select(-!!resp_id)
}

create_reli_prev <- function(n_att, n_class, profile_vec, strc) {
  prev <- double(n_att)

  for (i in (seq_len(n_class) - 1)) {
    for (k in (seq_len(n_att) - 1)) {
      if (profile_vec[(i + k * n_class) + 1] == 1) {
        prev[k + 1] <- prev[k + 1] + strc[i + 1]
      }
    }
  }

  return(prev)
}

create_reli_acc <- function(n_att, n_resp, binary_att, prob_att) {
  acc <- double(4 * n_att)

  for (i in (seq_len(n_resp) - 1)) {
    for (k in (seq_len(n_att) - 1)) {
      acc[(k * 4 + binary_att[(i + k * n_resp) + 1]) + 1] <-
        acc[(k * 4 + binary_att[(i + k * n_resp) + 1]) + 1] +
        (1 - prob_att[(i + k * n_resp) + 1])
      acc[(k * 4 + 2 + binary_att[(i + k * n_resp) + 1]) + 1] <-
        acc[(k * 4 + 2 + binary_att[(i + k * n_resp) + 1]) + 1] +
        (prob_att[(i + k * n_resp) + 1])
    }
  }

  return(acc)
}

create_reli_gamma <- function(n_att, n_resp, prob_att) {
  gamma <- double(n_att)

  for (i in (seq_len(n_resp) - 1)) {
    for (k in (seq_len(n_att) - 1)) {
      gamma[k + 1] <- gamma[k + 1] +
        (prob_att[(i + k * n_resp) + 1] *
          prob_att[(i + k * n_resp) + 1] +
          (1 - prob_att[(i + k * n_resp) + 1]) *
            (1 - prob_att[(i + k * n_resp) + 1]))
    }
  }

  for (k in (seq_len(n_att) - 1)) {
    gamma[k + 1] <- gamma[k + 1] / (n_resp)
  }

  return(gamma)
}

create_reli_class_att <- function(
  class_att,
  n_resp,
  n_att,
  n_class,
  binary_att,
  prob_class
) {
  for (i in (seq_len(n_resp) - 1)) {
    for (k in (seq_len(n_att) - 1)) {
      for (m in (seq_len(n_class) - 1)) {
        if (binary_att[(i + k * n_resp) + 1] == 1) {
          class_att[(m + k * n_class) + 1] <- class_att[(m + k * n_class) + 1] +
            prob_class[(m + i * n_class) + 1]
        }
      }
    }
  }

  return(class_att)
}

create_reli_consist <- function(
  n_att,
  n_resp,
  n_class,
  binary_att,
  class_att,
  prob_class,
  strc
) {
  consist <- double(4 * n_att)

  class_att <- create_reli_class_att(
    class_att = class_att,
    n_resp = n_resp,
    n_att = n_att,
    n_class = n_class,
    binary_att = binary_att,
    prob_class = prob_class
  )

  for (m in (seq_len(n_class) - 1)) {
    for (k in (seq_len(n_att) - 1)) {
      class_att[(m + k * n_class) + 1] <- class_att[(m + k * n_class) + 1] /
        ((n_resp + 0.0) * strc[m + 1])
      consist[(4 * k) + 1] <- consist[(4 * k) + 1] +
        ((1.0 - class_att[(m + k * n_class) + 1]) *
          (1.0 - class_att[(m + k * n_class) + 1]) *
          strc[m + 1])
      consist[(4 * k + 1) + 1] <- consist[(4 * k + 1) + 1] +
        ((1.0 - class_att[(m + k * n_class) + 1]) *
          (class_att[(m + k * n_class) + 1]) *
          strc[m + 1])
      consist[(4 * k + 2) + 1] <- consist[(4 * k + 1) + 1]
      consist[(4 * k + 3) + 1] <- consist[(4 * k + 3) + 1] +
        ((class_att[(m + k * n_class) + 1]) *
          (class_att[(m + k * n_class) + 1]) *
          strc[m + 1])
    }
  }

  return(consist)
}

create_reli_list <- function(
  n_resp,
  n_att,
  n_class,
  profile_vec,
  class_att,
  attr_probs,
  class_probs,
  binary_att,
  prob_att,
  prob_class,
  strc,
  att_names
) {
  prev <- create_reli_prev(
    n_att = n_att,
    n_class = n_class,
    profile_vec = profile_vec,
    strc = strc
  )

  acc <- create_reli_acc(
    n_att = n_att,
    n_resp = n_resp,
    binary_att = binary_att,
    prob_att = prob_att
  )
  new_acc <- array(
    acc,
    c(2, 2, n_att),
    dimnames = list(
      c("att_pred_0", "att_pred_1"),
      c("att_true_0", "att_true_1"),
      att_names
    )
  )

  gamma <- create_reli_gamma(
    n_att = n_att,
    n_resp = n_resp,
    prob_att = prob_att
  )

  consist <- create_reli_consist(
    n_att = n_att,
    n_resp = n_resp,
    n_class = n_class,
    binary_att = binary_att,
    class_att = class_att,
    prob_class = prob_class,
    strc = strc
  )
  new_consist <- array(
    consist,
    c(2, 2, n_att),
    dimnames = list(
      c("att_pred_1_0", "att_pred_1_1"),
      c("att_pred_2_0", "att_pred_2_1"),
      att_names
    )
  )

  ### Final List -----
  ret_list <- list(
    posterior = class_probs |>
      as.matrix() |>
      unname(),
    eap = attr_probs |>
      as.matrix() |>
      unname(),
    acc = new_acc,
    consist = new_consist,
    gamma = gamma,
    prev = prev,
    strc = strc
  )
  return(ret_list)
}

# Classification statistics for each attribute
#
# `tbl` is a 2 x 2 x attribute array of joint classification probabilities.
# Returns a tibble with one row per attribute: the agreement rate, followed by
# the statistics in `reli_stat_names`. When `zero_small` is `TRUE`, cells below
# 1e-10 are set to 0 first. When `square_tetra` is `TRUE`, the tetrachoric
# correlation is squared.
reli_stat_names <- c("lambda", "kappa", "youden", "tetra", "tp", "tn")

reli_table_stats <- function(tbl, zero_small = FALSE, square_tetra = FALSE) {
  stats <- apply(tbl, 3, function(m) {
    if (zero_small) {
      m[m < 1e-10] <- 0
    }
    agreement <- sum(diag(m)) / sum(m)
    tp <- m[2, 2] / sum(m[, 2])
    tn <- m[1, 1] / sum(m[, 1])
    mx <- max(apply(m / sum(m), 2, sum))
    tetra <- tetrachoric_2x2(m)
    c(
      agreement = agreement,
      lambda = (agreement - mx) / (1 - mx),
      kappa = cohens_kappa(m),
      youden = tp + tn - 1,
      tetra = if (square_tetra) tetra^2 else tetra,
      tp = tp,
      tn = tn
    )
  })

  tibble::as_tibble(t(stats), rownames = "attribute")
}

# Johnson & Sinharay (2018, Eq. 30)
cohens_kappa <- function(m) {
  m <- m / sum(m)
  chance <- sum(rowSums(m) * colSums(m))
  (sum(diag(m)) - chance) / (1 - chance)
}

reli_list <- function(model, threshold) {
  n_resp <- length(model@data$respondent_names)
  n_att <- length(model@model_spec@qmatrix_meta$attribute_names)
  n_class <- nrow(create_profiles(model@model_spec))
  profile_vec <- create_profiles(model@model_spec) |>
    as.matrix() |>
    as.vector()
  class_att <- double(n_class * n_att)

  probs <- lapply(
    score(model, summary = FALSE, force = TRUE),
    clean_predicted_probs,
    resp_id = model@data$respondent_identifier
  )
  class_probs <- probs$class_probabilities
  attr_probs <- probs$attribute_probabilities

  # map estimates
  binary_att <- attr_probs |>
    tibble::rowid_to_column(var = "resp_id") |>
    tidyr::pivot_longer(
      cols = -"resp_id",
      names_to = "attribute",
      values_to = "probability"
    ) |>
    dplyr::left_join(
      tibble::enframe(threshold, name = "attribute", value = "threshold"),
      by = "attribute",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      class = dplyr::case_when(
        .data$probability >= .data$threshold ~ 1L,
        .default = 0L
      )
    ) |>
    dplyr::select("resp_id", "attribute", "class") |>
    tidyr::pivot_wider(names_from = "attribute", values_from = "class") |>
    dplyr::select(dplyr::all_of(names(threshold))) |>
    as.matrix() |>
    unname() |>
    as.vector()

  # eap estimates
  prob_att <- attr_probs |>
    as.matrix() |>
    unname() |>
    as.vector()

  # class probs
  prob_class <- class_probs |>
    as.matrix() |>
    unname() |>
    t() |>
    as.vector()

  # structural parameters
  strc <- get_draws(model, vars = "Vc") |>
    posterior::as_draws_df() |>
    tibble::as_tibble() |>
    dplyr::select(dplyr::matches("^Vc")) |>
    dplyr::summarize(dplyr::across(dplyr::everything(), \(x) {
      mean(x, na.rm = TRUE)
    })) |>
    as.numeric()

  att_names <- names(model@model_spec@qmatrix_meta$attribute_names)

  res <- create_reli_list(
    n_resp = n_resp,
    n_att = n_att,
    n_class = n_class,
    profile_vec = profile_vec,
    class_att = class_att,
    attr_probs = attr_probs,
    class_probs = class_probs,
    binary_att = binary_att,
    prob_att = prob_att,
    prob_class = prob_class,
    strc = strc,
    att_names = att_names
  )

  return(res)
}

validate_threshold <- function(
  threshold,
  att_names,
  call = rlang::caller_env()
) {
  for (i in seq_along(threshold)) {
    check_number_decimal(threshold[i], arg = "threshold", call = call)
  }

  if (length(threshold) == 1) {
    threshold <- rep(threshold, length(att_names))
  } else if (length(threshold) != length(att_names)) {
    msg <- cli::cli_fmt(
      cli::cli_text(
        "{.arg threshold} must be length 1 or ",
        "{length(att_names)} (the number of attributes), ",
        "not {length(threshold)}"
      )
    )
    cli::cli_abort(msg, call = call)
  }

  if (is.null(names(threshold))) {
    threshold <- rlang::set_names(threshold, att_names)
  } else if (!identical(sort(att_names), sort(names(threshold)))) {
    bad_names <- setdiff(names(threshold), att_names) # nolint
    msg <- cli::cli_fmt(
      cli::cli_text(
        "{.arg threshold} contains unknown attribute names: ",
        "{cli::cli_vec(bad_names)}"
      )
    )
    cli::cli_abort(msg, call = call)
  }

  threshold[att_names]
}

check_reli_threshold <- function(
  reli,
  threshold,
  hint,
  call = rlang::caller_env()
) {
  map_acc <- reli$map_reliability$accuracy
  if (!"threshold" %in% names(map_acc)) {
    return(invisible(TRUE))
  }

  stored <- rlang::set_names(map_acc$threshold, map_acc$attribute)
  if (isTRUE(all.equal(stored[names(threshold)], threshold))) {
    return(invisible(TRUE))
  }

  cli::cli_warn(
    c(
      "!" = paste(
        "The stored reliability information was calculated with a different",
        "{.arg threshold} than the one requested."
      ),
      "i" = "Returning the stored results.",
      "i" = hint
    ),
    call = call
  )
  invisible(FALSE)
}

# Tetrachoric correlation for a 2 x 2 table of counts or proportions. This
# follows `psych::tetrachoric()` for a 2 x 2 table: if the table holds counts
# (sums to more than 1), empty cells are replaced with `correct`, the
# thresholds are set from the marginal proportions, and the correlation is
# the maximum likelihood estimate given the thresholds. Unlike psych, empty
# cells in a table of proportions contribute nothing to the likelihood (rather
# than `0 * log(0) = NaN`), so the estimate approaches -1 or 1 as it should.
tetrachoric_2x2 <- function(tab, correct = 0.5) {
  if (anyNA(tab) || sum(tab) <= 0) {
    return(NA_real_)
  }
  if (sum(tab) > 1 && min(tab) == 0 && correct > 0) {
    tab[tab == 0] <- correct
  }

  tab <- tab / sum(tab)
  row_cut <- stats::qnorm(colSums(tab))[1]
  col_cut <- stats::qnorm(rowSums(tab))[1]

  neg_loglik <- function(rho) {
    p11 <- pbvnorm(row_cut, col_cut, rho)
    p <- matrix(0, 2, 2)
    p[1, 1] <- p11
    p[2, 1] <- stats::pnorm(row_cut) - p11
    p[1, 2] <- stats::pnorm(col_cut) - p11
    p[2, 2] <- 1 - stats::pnorm(row_cut) - p[1, 2]
    p <- pmax(p, .Machine$double.xmin)
    -sum(tab[tab > 0] * log(p[tab > 0]))
  }

  stats::optimize(neg_loglik, interval = c(-1, 1))$minimum
}

# Standard bivariate normal CDF, P(X <= h, Y <= k) with correlation `rho`.
# Uses Phi2(h, k, rho) = Phi(h) * Phi(k) + integral from 0 to rho of
# phi2(h, k, r) dr, with r = sin(theta) so the integrand is bounded as rho
# approaches -1 or 1.
pbvnorm <- function(h, k, rho) {
  independent <- stats::pnorm(h) * stats::pnorm(k)
  if (!is.finite(h) || !is.finite(k) || rho == 0) {
    return(independent)
  }

  integrand <- function(theta) {
    exp(-(h^2 + k^2 - 2 * h * k * sin(theta)) / (2 * cos(theta)^2))
  }
  integral <- stats::integrate(integrand, 0, asin(rho), rel.tol = 1e-10)

  independent + integral$value / (2 * pi)
}
