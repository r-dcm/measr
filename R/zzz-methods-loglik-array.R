#' Extract the log-likelihood of an estimated model
#'
#' @description
#' `loglik_array()` calculates the log-likelihood for an estimated model via
#' the generated quantities functionality in *Stan* and returns the draws of
#' the `log_lik` parameter.
#'
#' # Methods
#' `loglik_array()` is an S7 generic with methods available for the following
#' classes:
#'
#' `r doclisting::methods_list("loglik_array")`
#'
#' @param model A [measrdcm][dcm_estimate()] object.
#' @param ... Unused. For future extensions.
#'
#' @return A "[`draws_array`][posterior::draws_array()]" object containing the
#'   log-likelihood estimates for the model.
#' @export
#' @examplesIf measr_examples()
#' rstn_mdm_lcdm <- dcm_estimate(
#'   dcm_specify(dcmdata::mdm_qmatrix, identifier = "item"),
#'   data = dcmdata::mdm_data,
#'   missing = NA,
#'   identifier = "respondent",
#'   method = "optim",
#'   seed = 63277,
#'   backend = "rstan"
#' )
#'
#' loglik_array(rstn_mdm_lcdm)
loglik_array <- S7::new_generic("loglik_array", "model")


S7::method(loglik_array, measrdcm) <- function(model) {
  mod <- run_gqs(
    model,
    draws = get_draws(model, vars = c("log_Vc", "pi")),
    data = stan_data(model),
    quantities = list(loglik = TRUE),
    precompiled = stanmodels$gqs_loglik
  )

  extract_stan_draws(
    backend = model@backend,
    method = gqs(),
    model = mod,
    vars = "log_lik"
  )
}


loglik <- S7::new_generic("loglik", "model")

S7::method(loglik, measrdcm) <- function(model) {
  calc_loglik(model@backend, model@method, model = model)
}

calc_loglik <- S7::new_generic(
  "calc_loglik",
  c("backend", "method"),
  function(backend, method, model) {
    S7::S7_dispatch()
  }
)

S7::method(calc_loglik, list(stanbackend, stanmethod)) <-
  function(backend, method, model) {
    log_lik <- loglik_array(model)
    sum(apply(log_lik, c(3), mean))
  }
