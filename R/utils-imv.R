# IMV values -------------------------------------------------------------------
# Entropy of a coin with weight `w`, i.e., the expected log-likelihood of a
# single toss of the coin.
coin_entropy <- function(w) {
  w * log(w) + (1 - w) * log(1 - w)
}

# Find the weight of the coin that has the same expected log-likelihood as the
# mean log-likelihood of a set of predictions (Domingue et al., 2025, Eq. 3).
# The coin weight is bounded to [0.5, 1). Predictions that are worse than a
# fair coin (i.e., a mean log-likelihood below log(0.5)) are given a weight of
# 0.5, consistent with the reference implementation.
imv_coin <- function(ll_mean) {
  lower <- 0.5
  upper <- 1 - 1e-12

  if (ll_mean <= coin_entropy(lower)) {
    return(lower)
  }
  if (ll_mean >= coin_entropy(upper)) {
    return(upper)
  }

  stats::uniroot(
    \(w) coin_entropy(w) - ll_mean,
    lower = lower,
    upper = upper,
    tol = .Machine$double.eps^0.75
  )$root
}

# Mean Bernoulli log-likelihood of observed responses `y` given predicted
# probabilities `p`. Predictions are bounded away from 0 and 1 to avoid
# infinite log-likelihoods.
mean_bernoulli_ll <- function(y, p) {
  p <- pmin(pmax(p, 1e-10), 1 - 1e-10)
  mean(y * log(p) + (1 - y) * log(1 - p))
}

# The InterModel Vigorish for enhanced predictions `p1` relative to baseline
# predictions `p0` for observed binary responses `y` (Domingue et al., 2025,
# Eq. 6).
imv_value <- function(y, p0, p1) {
  w0 <- imv_coin(mean_bernoulli_ll(y, p0))
  w1 <- imv_coin(mean_bernoulli_ll(y, p1))
  (w1 - w0) / w0
}

# response-level predictions ---------------------------------------------------
# Predicted probabilities of a correct response for a single parameter draw.
#
# * `pi`: An I x C matrix of item response probabilities for each class.
# * `log_vc`: A length C vector of (log) structural parameters.
# * `cond`: A list with integer vectors `resp`, `item`, and `score`. These are
#   the observed responses used to estimate each respondent's posterior class
#   probabilities.
# * `target`: A list with integer vectors `resp` and `item`, defining the
#   responses to be predicted. If `NULL`, the responses in `cond` are predicted
#   and each response is excluded from its own respondent's posterior (i.e.,
#   leave-one-response-out).
# * `num_resp`: Total number of respondents. Respondents with no responses in
#   `cond` have posterior class probabilities equal to the structural
#   parameters.
predict_responses <- function(pi, log_vc, cond, target = NULL, num_resp) {
  log_pi <- log(pi)
  log_1m_pi <- log(1 - pi)

  # log-likelihood of each conditioning response in each class
  cond_ll <- log_pi[cond$item, , drop = FALSE] * cond$score +
    log_1m_pi[cond$item, , drop = FALSE] * (1 - cond$score)

  # log joint probability of each respondent's responses in each class
  resp_ll <- rowsum(cond_ll, group = cond$resp, reorder = TRUE)
  log_joint <- matrix(
    log_vc,
    nrow = num_resp,
    ncol = length(log_vc),
    byrow = TRUE
  )
  resp_rows <- as.integer(rownames(resp_ll))
  log_joint[resp_rows, ] <- log_joint[resp_rows, , drop = FALSE] + resp_ll

  if (is.null(target)) {
    target_log_post <- log_joint[cond$resp, , drop = FALSE] - cond_ll
    target_item <- cond$item
  } else {
    target_log_post <- log_joint[target$resp, , drop = FALSE]
    target_item <- target$item
  }

  # normalize to posterior class probabilities
  target_log_post <- target_log_post - apply(target_log_post, 1, max)
  target_post <- exp(target_log_post)
  target_post <- target_post / rowSums(target_post)

  rowSums(target_post * pi[target_item, , drop = FALSE])
}

# Average predicted probabilities over all draws of `pi` and `log_Vc`, giving
# posterior predictive probabilities of a correct response.
predict_responses_draws <- function(draws, num_items, num_classes, ...) {
  draws <- posterior::as_draws_matrix(draws)
  pi_cols <- paste0(
    "pi[",
    rep(seq_len(num_items), times = num_classes),
    ",",
    rep(seq_len(num_classes), each = num_items),
    "]"
  )
  vc_cols <- paste0("log_Vc[", seq_len(num_classes), "]")
  draws_pi <- unclass(draws[, pi_cols, drop = FALSE])
  draws_vc <- unclass(draws[, vc_cols, drop = FALSE])

  total <- 0
  for (s in seq_len(nrow(draws_pi))) {
    total <- total +
      predict_responses(
        pi = matrix(draws_pi[s, ], nrow = num_items, ncol = num_classes),
        log_vc = draws_vc[s, ],
        ...
      )
  }
  total / nrow(draws_pi)
}

# Item p-values (proportion of correct responses) as baseline predictions. If
# `target` is `NULL`, the predictions for the responses in `cond` exclude the
# response being predicted (i.e., leave-one-response-out).
predict_item_pvalues <- function(cond, target = NULL, num_items) {
  item_n <- tabulate(cond$item, nbins = num_items)
  item_sum <- vapply(
    split(cond$score, factor(cond$item, levels = seq_len(num_items))),
    sum,
    double(1)
  )
  overall <- mean(cond$score)

  if (is.null(target)) {
    n <- item_n[cond$item] - 1
    pval <- (item_sum[cond$item] - cond$score) / n
    pval[n < 1] <- (sum(cond$score) - cond$score[n < 1]) /
      (length(cond$score) - 1)
  } else {
    n <- item_n[target$item]
    pval <- item_sum[target$item] / n
    pval[n < 1] <- overall
  }

  unname(pval)
}

# Convert cleaned response data to the integer list used for predictions,
# using the item indices of the estimated model.
imv_response_list <- function(clean_data, model) {
  list(
    resp = as.integer(clean_data$resp_id),
    item = unname(model@data$item_names[as.character(clean_data$item_id)]),
    score = as.integer(clean_data$score)
  )
}

# Out-of-sample predictions used for calculating the IMV. Returns a tibble with
# one row per predicted response, including the `fold` the response was
# predicted in, the model's predicted probability (`prob`), and the item
# p-value baseline prediction (`item_prob`).
imv_predictions <- function(
  model,
  cv = "loro",
  folds = 5,
  seed = NULL,
  newdata = NULL,
  missing = NA,
  identifier = NULL,
  ndraws = NULL,
  ...
) {
  num_items <- nrow(model@model_spec@qmatrix)

  if (!is.null(newdata)) {
    newdata <- imv_clean_newdata(
      model,
      newdata = newdata,
      missing = missing,
      identifier = identifier
    )
    cond <- imv_response_list(newdata$clean_data, model)
    train <- imv_response_list(model@data$clean_data, model)

    preds <- tibble::tibble(
      newdata$clean_data,
      fold = 1L,
      prob = imv_draw_predictions(
        model,
        ndraws = ndraws,
        cond = cond,
        num_resp = length(newdata$respondent_names)
      ),
      item_prob = predict_item_pvalues(train, target = cond, num_items)
    )
  } else if (cv == "loro") {
    cond <- imv_response_list(model@data$clean_data, model)

    preds <- tibble::tibble(
      model@data$clean_data,
      fold = 1L,
      prob = imv_draw_predictions(
        model,
        ndraws = ndraws,
        cond = cond,
        num_resp = length(model@data$respondent_names)
      ),
      item_prob = predict_item_pvalues(cond, num_items = num_items)
    )
  }

  preds
}

imv_draw_predictions <- function(model, ndraws, ...) {
  if (S7::S7_inherits(model@method, optim)) {
    ndraws <- NULL
  }
  draws <- get_draws(model, vars = c("log_Vc", "pi"), ndraws = ndraws)
  num_classes <- length(grep("^log_Vc\\[", posterior::variables(draws)))

  predict_responses_draws(
    draws,
    num_items = nrow(model@model_spec@qmatrix),
    num_classes = num_classes,
    ...
  )
}

imv_clean_newdata <- function(model, newdata, missing, identifier) {
  check_string(identifier, allow_null = TRUE)
  missing <- rdcmchecks::check_missing(missing)
  rdcmchecks::clean_data(
    newdata,
    identifier = identifier,
    missing = missing,
    cleaned_qmatrix = list(
      clean_qmatrix = model@model_spec@qmatrix,
      attribute_names = model@model_spec@qmatrix_meta$attribute_names,
      item_identifier = model@model_spec@qmatrix_meta$item_identifier,
      item_names = model@model_spec@qmatrix_meta$item_names
    ),
    valid_names = model@data$item_names,
    arg_qmatrix = "x"
  )
}
