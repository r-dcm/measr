#' @importFrom loo loo
#' @export
loo::loo

#' @importFrom loo waic
#' @export
loo::waic

#' @importFrom loo loo_compare
#' @export
loo::loo_compare

#' Relative fit for Bayesian models
#'
#' For models estimated with MCMC, relative model fit comparisons can be made
#' using the LOO-CV or WAIC indicates (Vehtari et al., 2017). These functions
#' are wrappers for the [loo][loo::loo-package] package. See the loo package
#' [vignettes](https://mc-stan.org/loo/articles/) for details on the
#' implementation.
#'
#' @inheritParams loo::loo
#' @param x A [measrdcm][dcm_estimate()] object.
#' @param ... For `loo()` and `waic()`, additional arguments passed to
#'   [loo::loo.array()] or [loo::waic.array()], respectively.
#'   For `loo_compare()`, additional [measrdcm][dcm_estimate()] objects to be
#'   compared to `x`.
#' @param force If the \acronym{LOO} criterion has already been added to the
#'   model object with [add_criterion()], should it be recalculated. Default is
#'   `FALSE`.
#'
#' @concept Bayesian
#'
#' @return For `loo()` and `waic()`, the information criteria returned by
#'   [loo::loo.array()] or [loo::waic.array()], respectively.
#' @name loo-waic
#'
#' @references Vehtari, A., Gelman, A., & Gabry, J. (2017). Practical Bayesian
#'   model evaluation using leave-one-out cross-validation and WAIC.
#'   *Statistics and Computing, 27*(5), 1413-1432.
#'   \doi{10.1007/s11222-016-9696-4}
#' @export
`loo.measr::measrdcm` <- function(x, ..., r_eff = NA, force = FALSE) {
  if (!rlang::is_empty(x@criteria$loo) && !force) {
    return(x@criteria$loo)
  }

  if (S7::S7_inherits(x@method, optim)) {
    arg <- rlang::caller_arg(x) # nolint: object_usage_linter.
    cli::cli_abort(
      paste(
        "{.arg {arg}} must be estimated with a method that supports",
        "posterior distributions (e.g., \"mcmc\", \"variational\") to",
        "estimate the LOO"
      )
    )
  }

  log_lik_array <- loglik_array(x)
  loo::loo(log_lik_array, r_eff = r_eff, ...)
}

#' @rdname loo-waic
#' @export
`waic.measr::measrdcm` <- function(x, ..., force = FALSE) {
  if (!rlang::is_empty(x@criteria$waic) && !force) {
    return(x@criteria$waic)
  }

  if (S7::S7_inherits(x@method, optim)) {
    arg <- rlang::caller_arg(x) # nolint: object_usage_linter.
    cli::cli_abort(
      paste(
        "{.arg {arg}} must be estimated with a method that supports",
        "posterior distributions (e.g., \"mcmc\", \"variational\") to",
        "estimate the WAIC"
      )
    )
  }

  log_lik_array <- loglik_array(x)
  loo::waic(log_lik_array, ...)
}

#' @param criterion The name of the criterion to be extracted from the
#'   `x` for comparison.
#' @param model_names Names given to each provided model in the comparison
#'   output. If `NULL` (the default), the names will be parsed from the names of
#'   the objects passed for comparison.
#'
#' @return For `loo_compare()`, the criterion comparison returned by
#'  [loo::loo_compare()], unmodified. Models are labeled with `model_names`.
#'  Beginning with loo 2.10.0, this is a data frame with a `model` column and
#'  additional diagnostic columns (e.g., `p_worse`); earlier versions of loo
#'  return a matrix with the model names as row names.
#' @rdname loo-waic
#' @export
`loo_compare.measr::measrdcm` <- function(
  x,
  ...,
  criterion = c("loo", "waic"),
  model_names = NULL
) {
  models <- collect_models(
    x,
    ...,
    model_names = model_names,
    x_arg = rlang::caller_arg(x)
  )
  criterion <- rlang::arg_match(criterion, values = c("loo", "waic"))

  all_models <- rlang::set_names(models$models, models$model_names)
  crit_list <- lapply(all_models, find_criterion, criterion = criterion)
  loo::loo_compare(crit_list)
}

# utilities --------------------------------------------------------------------
find_criterion <- function(model, criterion) {
  if (!rlang::is_empty(model@criteria[[criterion]])) {
    return(model@criteria[[criterion]])
  }

  withr::with_output_sink(nullfile(), do.call(criterion, list(x = model)))
}
