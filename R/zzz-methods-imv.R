#' InterModel Vigorish for model comparisons
#'
#' @description
#' Calculate the InterModel Vigorish (IMV; Domingue et al., 2024, 2025) to
#' quantify the improvement in the prediction of item responses offered by one
#' model relative to another. The IMV translates the predictive accuracy of
#' each model into the weight of a coin with the same level of uncertainty, and
#' then describes the difference between the models as the expected winnings
#' of a bet (per dollar wagered) that is placed with knowledge of the more
#' accurate coin.
#'
#' # Methods
#' `imv()` is an S7 generic with methods available for the following classes:
#'
#' `r doclisting::methods_list("imv")`
#'
#' @param x A [measrdcm][dcm_estimate()] object.
#' @param ... Additional [measrdcm][dcm_estimate()] objects to be compared to
#'   `x`. All models must be estimated with the same data.
#' @param null_model A naive baseline model to compare each model to. Must be
#'   `"item"` (the default), which predicts each response with the proportion of
#'   correct responses to the item (i.e., the item p-value), or `NULL` to only
#'   compare the models provided to `x` and `...`.
#' @param cv The cross-validation strategy used to generate out-of-sample
#'   predictions when `newdata` is not supplied. Options are `"loro"` (the
#'   default) for leave-one-response-out predictions or `"kfold"` for k-fold
#'   cross-validation. See Details.
#' @param folds The number of folds to use when `cv = "kfold"`.
#' @param seed The seed used to assign responses to folds and to refit models
#'   when `cv = "kfold"`. If `NULL` (the default), the seed from any k-fold
#'   predictions already stored in the models with [add_criterion()] is used.
#'   Otherwise a random seed is used.
#' @param newdata Optional new data with responses from respondents not
#'   included in the estimation of the models. If provided, `newdata` should be
#'   a data frame with 1 row per respondent and 1 column per item. If `NULL`
#'   (the default), predictions are made for the data used to estimate the
#'   models, using the cross-validation strategy specified by `cv`.
#' @param missing An `R` expression specifying how missing data in `newdata` is
#'   coded (e.g., `NA`, `"."`, `-99`, etc.). The default is `NA`.
#' @param identifier Optional. Variable name of a column in `newdata` that
#'   contains respondent identifiers. `NULL` (the default) indicates that no
#'   identifiers are present in the data, and row numbers will be used as
#'   identifiers.
#' @param model_names Names given to each provided model in the comparison
#'   output. If `NULL` (the default), the names will be parsed from the names of
#'   the objects passed for comparison.
#' @param ndraws The number of posterior draws used to calculate the predicted
#'   probabilities. If `NULL` (the default), all draws are used. Ignored for
#'   models estimated with `method = "optim"`.
#' @param refit_args A list of additional arguments passed to [dcm_estimate()]
#'   (and on to *Stan*) when models are refit for `cv = "kfold"` (e.g.,
#'   `list(iter = 1000, chains = 2)`). Models are refit with the same
#'   specification, method, and backend as the original model, using the
#'   defaults of [dcm_estimate()] for any arguments not specified.
#' @param force If out-of-sample predictions have already been added to the
#'   model objects with [add_criterion()], should they be recalculated. Default
#'   is `FALSE`.
#'
#' @details
#' For each model, the IMV uses predicted probabilities of a correct response
#' for every observed response. To calculate the IMV, we first find the mean
#' log-likelihood of the observed responses given each set of predictions, and
#' then find the weight, \eqn{w}, of a coin whose expected log-likelihood is
#' equal to the mean log-likelihood (Domingue et al., 2025, Equation 3). The
#' IMV for an enhanced model relative to a baseline model is then
#' \eqn{(w_1 - w_0) / w_0}, where \eqn{w_0} and \eqn{w_1} are the coin weights
#' for the baseline and enhanced models, respectively. Positive values indicate
#' that the enhanced model provides better predictions than the baseline model.
#' The IMV is not symmetric. The model provided to `x` is the baseline model
#' in all of its comparisons. The first model in `...` is the enhanced model
#' when compared to `x`, and the baseline model when compared to all other
#' models in `...`, and so on.
#'
#' Because the IMV is based on the unadjusted likelihood, it will favor more
#' complex models when calculated with the same data used to estimate the
#' models. Therefore, the IMV is calculated using out-of-sample predictions.
#' Three options are available:
#'
#' * `cv = "loro"`: Leave-one-response-out predictions. Each response is
#'   predicted using the estimated item parameters and the respondent's
#'   posterior class probabilities calculated from all of their *other*
#'   responses. This requires no additional model estimation, but the item
#'   parameters are still estimated with the response being predicted, so the
#'   IMV may still slightly favor more complex models.
#' * `cv = "kfold"`: The "missing response" k-fold cross-validation used by
#'   Domingue et al. (2024). Responses are divided into `folds` folds, and for
#'   each fold, the model is refit to the responses in all other folds. The
#'   responses in the fold are then predicted from the refit model's item
#'   parameters and the respondent's posterior class probabilities based on
#'   their responses in the other folds. Folds are stratified by respondent and
#'   item, so that every respondent and item is included in the training data
#'   for every fold. The IMV is calculated in each fold and averaged, and the
#'   standard deviation of the IMV across folds is reported as a measure of
#'   uncertainty. This is the most rigorous option, but requires estimating
#'   each model `folds` times.
#' * `newdata`: Predictions for respondents that were not used to estimate the
#'   models (e.g., a holdout sample). Each response is predicted using the
#'   estimated item parameters and the respondent's posterior class
#'   probabilities calculated from all of their other responses.
#'
#' For models estimated with a method that results in posterior distributions
#' (e.g., "mcmc", "variational"), predicted probabilities are the posterior
#' predictive probabilities (i.e., the mean of the predicted probability across
#' posterior draws).
#'
#' Because the IMV is the expected winnings of a bet, values are comparable
#' across models and data sets. For context, Domingue et al. (2024) found that
#' predictions from a 1-parameter logistic item response theory model improved
#' upon predictions from item p-values with an IMV of about 0.1, and a
#' 2-parameter logistic model improved upon a 1-parameter logistic model with
#' an IMV of about 0.01.
#'
#' @concept Bayes
#'
#' @return A [tibble][tibble::tibble-package] with one row per model comparison
#'   and the following columns:
#'   * `baseline`: The baseline model in the comparison.
#'   * `enhanced`: The enhanced model in the comparison.
#'   * `imv`: The estimated IMV.
#'   * `imv_sd`: Only when `cv = "kfold"`. The standard deviation of the IMV
#'     across folds.
#' @export
#'
#' @references Domingue, B. W., Kanopka, K., Kapoor, R., Pohl, S.,
#'   Chalmers, R. P., Rahal, C., & Rhemtulla, M. (2024). The InterModel
#'   Vigorish as a lens for understanding (and quantifying) the value of item
#'   response models for dichotomously coded items. *Psychometrika, 89*(3),
#'   1034-1054. \doi{10.1007/s11336-024-09977-2}
#' @references Domingue, B. W., Rahal, C., Faul, J., Freese, J., Kanopka, K.,
#'   Rigos, A., Stenhaug, B., & Tripathi, A. S. (2025). The InterModel Vigorish
#'   (IMV) as a flexible and portable approach for quantifying predictive
#'   accuracy with binary outcomes. *PLOS ONE, 20*(3), e0316491.
#'   \doi{10.1371/journal.pone.0316491}
#'
#' @examplesIf measr_examples()
#' mdm_dina <- dcm_estimate(
#'   dcm_specify(
#'     qmatrix = dcmdata::mdm_qmatrix,
#'     identifier = "item",
#'     measurement_model = dina()
#'   ),
#'   data = dcmdata::mdm_data,
#'   identifier = "respondent",
#'   method = "optim",
#'   seed = 63277
#' )
#'
#' mdm_lcdm <- dcm_estimate(
#'   dcm_specify(
#'     qmatrix = dcmdata::mdm_qmatrix,
#'     identifier = "item",
#'     measurement_model = lcdm()
#'   ),
#'   data = dcmdata::mdm_data,
#'   identifier = "respondent",
#'   method = "optim",
#'   seed = 63277
#' )
#'
#' imv(mdm_dina, mdm_lcdm)
#'
#' imv(mdm_dina, mdm_lcdm, cv = "kfold", folds = 2, seed = 1234)
imv <- S7::new_generic(
  "imv",
  "x",
  function(
    x,
    ...,
    null_model = "item",
    cv = c("loro", "kfold"),
    folds = 5,
    seed = NULL,
    newdata = NULL,
    missing = NA,
    identifier = NULL,
    model_names = NULL,
    ndraws = NULL,
    refit_args = list(),
    force = FALSE
  ) {
    S7::S7_dispatch()
  }
)

S7::method(imv, measrdcm) <- function(
  x,
  ...,
  null_model = "item",
  cv = c("loro", "kfold"),
  folds = 5,
  seed = NULL,
  newdata = NULL,
  missing = NA,
  identifier = NULL,
  model_names = NULL,
  ndraws = NULL,
  refit_args = list(),
  force = FALSE
) {
  # errors are reported for the `imv()` call, rather than the method
  call <- rlang::caller_env()

  # check models ---------------------------------------------------------------
  dots <- rlang::dots_list(..., .named = TRUE)
  dots_check <- vapply(dots, S7::S7_inherits, logical(1), class = measrdcm)
  if (!all(dots_check)) {
    msg <- paste(
      "{.arg {cli::cli_vec(names(dots)[!dots_check])}} must",
      "{?be a/be a/all be} {.cls measrdcm} object{?s}"
    )
    cli::cli_abort(msg, call = call)
  }
  all_models <- c(list(x), dots)

  check_character(model_names, allow_null = TRUE, call = call)
  if (is.null(model_names)) {
    model_names <- c(rlang::caller_arg(x), names(dots))
  } else if (length(model_names) != length(all_models)) {
    rdcmchecks::abort_bad_argument(
      arg = "model_names",
      must = glue::glue(
        "be of length {length(all_models)}, ",
        "the same as the number of models provided"
      ),
      not = length(model_names),
      call = call
    )
  }

  same_data <- vapply(
    all_models,
    \(m) identical(m@data$clean_data, x@data$clean_data),
    logical(1)
  )
  if (!all(same_data)) {
    cli::cli_abort(
      paste(
        "All models must be estimated with the same data to calculate the",
        "IMV, but {.val {model_names[!same_data]}}",
        "{cli::qty(sum(!same_data))}{?was/were} estimated with different",
        "data than {.val {model_names[1]}}."
      ),
      call = call
    )
  }

  # check arguments ------------------------------------------------------------
  if (!is.null(null_model)) {
    null_model <- rlang::arg_match(
      null_model,
      values = "item",
      error_call = call
    )
  }
  if (length(all_models) == 1 && is.null(null_model)) {
    cli::cli_abort(
      paste(
        "At least two models must be provided to calculate the IMV when",
        "{.arg null_model} is {.code NULL}."
      ),
      call = call
    )
  }
  cv <- rlang::arg_match(cv, values = c("loro", "kfold"), error_call = call)
  if (!is.null(newdata) && cv == "kfold") {
    cli::cli_abort(
      "{.arg newdata} cannot be used with {.code cv = \"kfold\"}.",
      call = call
    )
  }
  check_number_whole(folds, min = 2, call = call)
  check_number_whole(seed, allow_null = TRUE, call = call)
  check_number_whole(ndraws, min = 1, allow_null = TRUE, call = call)
  bad_refit_args <- !is.list(refit_args) ||
    (length(refit_args) > 0 && !rlang::is_named(refit_args))
  if (bad_refit_args) {
    rdcmchecks::abort_bad_argument(
      arg = "refit_args",
      must = "be a named list",
      call = call
    )
  }
  check_bool(force, call = call)

  # get predictions ------------------------------------------------------------
  if (cv == "kfold" && is.null(seed)) {
    seed <- cached_imv_seed(all_models, folds = folds, force = force)
  }
  if (cv == "kfold" && is.null(seed)) {
    seed <- sample.int(.Machine$integer.max, 1)
  }

  all_preds <- lapply(all_models, \(m) {
    cached <- if (is.null(newdata) && !force) {
      cached_imv_predictions(m, cv = cv, folds = folds, seed = seed)
    }
    if (!is.null(cached)) {
      return(cached)
    }

    do.call(
      imv_predictions,
      c(
        list(
          model = m,
          cv = cv,
          folds = folds,
          seed = seed,
          newdata = newdata,
          missing = missing,
          identifier = identifier,
          ndraws = ndraws
        ),
        refit_args
      )
    )
  })

  # calculate imv --------------------------------------------------------------
  obs <- all_preds[[1]][, c("score", "fold")]
  all_probs <- c(
    if (!is.null(null_model)) list(all_preds[[1]]$item_prob),
    lapply(all_preds, \(p) p$prob)
  )
  all_names <- c(null_model, model_names)

  pairs <- utils::combn(seq_along(all_probs), m = 2)

  imv_res <- lapply(seq_len(ncol(pairs)), \(i) {
    fold_imv <- vapply(
      split(seq_len(nrow(obs)), obs$fold),
      \(rows) {
        imv_value(
          y = obs$score[rows],
          p0 = all_probs[[pairs[1, i]]][rows],
          p1 = all_probs[[pairs[2, i]]][rows]
        )
      },
      double(1)
    )

    res <- tibble::tibble(
      baseline = all_names[pairs[1, i]],
      enhanced = all_names[pairs[2, i]],
      imv = mean(fold_imv)
    )
    if (cv == "kfold" && is.null(newdata)) {
      res$imv_sd <- stats::sd(fold_imv)
    }
    res
  })

  dplyr::bind_rows(imv_res)
}

# utilities --------------------------------------------------------------------
# Stored out-of-sample predictions that match the requested settings.
cached_imv_predictions <- function(model, cv, folds, seed) {
  cached <- model@criteria$imv
  if (rlang::is_empty(cached)) {
    return(NULL)
  }

  settings <- cached$settings
  match <- identical(settings$cv, cv) &&
    (cv == "loro" ||
      (identical(as.integer(settings$folds), as.integer(folds)) &&
        identical(as.integer(settings$seed), as.integer(seed))))

  if (match) cached$predictions else NULL
}

# The seed of the first stored k-fold predictions with the requested number of
# folds, so that models with stored predictions can be compared without
# respecifying the seed.
cached_imv_seed <- function(models, folds, force) {
  if (force) {
    return(NULL)
  }

  for (m in models) {
    settings <- m@criteria$imv$settings
    if (
      identical(settings$cv, "kfold") &&
        identical(as.integer(settings$folds), as.integer(folds))
    ) {
      return(settings$seed)
    }
  }

  NULL
}
