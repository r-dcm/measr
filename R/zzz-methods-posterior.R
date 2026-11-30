#' @importFrom posterior as_draws
#' @export
posterior::as_draws

#' @export
`as_draws.measr::measrdcm` <- function(x, ...) {
  if (S7::S7_inherits(x@backend, rstan) && S7::S7_inherits(x@method, optim)) {
    return(posterior::as_draws(t(as.matrix(x@model$par))))
  }

  if (S7::S7_inherits(x@backend, stanli)) {
    draws <- extract_stan_draws(x@backend, x@method, model = x, vars = NULL)
    return(posterior::as_draws(draws))
  }

  posterior::as_draws(x@model, ...)
}
