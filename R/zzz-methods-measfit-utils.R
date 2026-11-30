# algorithm --------------------------------------------------------------------
get_algorithm <- S7::new_generic("get_algorithm", c("backend", "method"))

S7::method(get_algorithm, list(rstan, optim)) <-
  function(backend, method, ..., args) {
    args$algorithm
  }

S7::method(get_algorithm, list(cmdstanr, optim)) <-
  function(backend, method, ..., args) {
    args$algorithm
  }

S7::method(get_algorithm, list(cmdstanr, pathfinder)) <-
  function(backend, method, ..., model) {
    model$metadata()$method
  }

S7::method(get_algorithm, list(rstan, stanmethod)) <-
  function(backend, method, ..., model) {
    model@stan_args[[1]][["algorithm"]]
  }

S7::method(get_algorithm, list(cmdstanr, stanmethod)) <-
  function(backend, method, ..., model) {
    model$metadata()$algorithm
  }

S7::method(get_algorithm, list(stanli, mcmc)) <-
  function(backend, method, ...) {
    "NUTS"
  }

S7::method(get_algorithm, list(stanli, optim)) <-
  function(backend, method, ...) {
    "lbfgs"
  }

# variational fits record "meanfield" or "fullrank", pathfinder "pathfinder"
S7::method(get_algorithm, list(stanli, stanmethod)) <-
  function(backend, method, ..., model) {
    model$algorithm
  }

# version info -----------------------------------------------------------------
get_version_info <- S7::new_generic("get_version_info", "backend")

S7::method(get_version_info, rstan) <- function(backend) {
  list(
    R = base::getRversion(),
    `R-measr` = utils::packageVersion("measr"),
    `R-rstan` = utils::packageVersion("rstan"),
    `R-StanHeaders` = utils::packageVersion("StanHeaders"),
    Stan = as.package_version(rstan::stan_version())
  )
}

S7::method(get_version_info, cmdstanr) <- function(backend) {
  list(
    R = base::getRversion(),
    `R-measr` = utils::packageVersion("measr"),
    `R-cmdstanr` = utils::packageVersion("cmdstanr"),
    CmdStan = as.package_version(cmdstanr::cmdstan_version())
  )
}

S7::method(get_version_info, stanli) <- function(backend) {
  list(
    R = base::getRversion(),
    `R-measr` = utils::packageVersion("measr"),
    `R-stanli` = utils::packageVersion("stanli"),
    `stanli-build` = stanli::stanli_build_id()
  )
}
