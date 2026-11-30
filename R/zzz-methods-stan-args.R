default_stan_args <- S7::new_generic(
  "default_stan_args",
  c("backend", "method")
)

# methods ----------------------------------------------------------------------
S7::method(default_stan_args, list(rstan, mcmc)) <-
  function(backend, method, ..., user_args = list()) {
    user_names <- names(user_args)
    new_control <- if ("control" %in% user_names) {
      utils::modifyList(list(adapt_delta = 0.95), user_args$control)
    } else {
      list(adapt_delta = 0.95)
    }

    default_iter <- ifelse("iter" %in% user_names, user_args$iter, 4000)
    default_warmup <- ifelse(
      "warmup" %in% user_names,
      user_args$warmup,
      default_iter / 2
    )

    list(
      iter = default_iter,
      warmup = default_warmup,
      chains = 4,
      cores = getOption("mc.cores", 1L),
      control = new_control
    )
  }

S7::method(default_stan_args, list(cmdstanr, mcmc)) <-
  function(backend, method, ...) {
    list(
      iter_sampling = 2000,
      iter_warmup = 2000,
      chains = 4,
      parallel_chains = getOption("mc.cores", 1L),
      adapt_delta = 0.95
    )
  }

S7::method(default_stan_args, list(stanli, mcmc)) <-
  function(backend, method, ...) {
    # If `mc.cores` is not set, `parallel_chains = NULL` uses stanli's default
    # of running all chains in parallel.
    list(
      samples = 2000,
      warmup = 2000,
      chains = 4,
      parallel_chains = getOption("mc.cores"),
      delta = 0.95
    )
  }

S7::method(default_stan_args, list(rstan, optim)) <-
  function(backend, method, ...) {
    list(algorithm = "LBFGS")
  }

S7::method(default_stan_args, list(cmdstanr, optim)) <-
  function(backend, method, ...) {
    list(algorithm = "lbfgs")
  }

S7::method(default_stan_args, list(stanli, optim)) <-
  function(backend, method, ...) {
    list()
  }

S7::method(default_stan_args, list(rstan, variational)) <-
  function(backend, method, ...) {
    list(tol_rel_obj = 0.001, iter = 10000, output_samples = 2000)
  }

S7::method(default_stan_args, list(cmdstanr, variational)) <-
  function(backend, method, ...) {
    list(tol_rel_obj = 0.001, iter = 10000, draws = 2000)
  }

S7::method(default_stan_args, list(stanli, variational)) <-
  function(backend, method, ...) {
    list(tol_rel_obj = 0.001, iter = 10000, draws = 2000)
  }

S7::method(default_stan_args, list(cmdstanr, pathfinder)) <-
  function(backend, method, ...) {
    list(
      tol_rel_obj = 0.001,
      single_path_draws = 1000,
      num_paths = 4,
      draws = 2000
    )
  }

# stanli only supports a single path
S7::method(default_stan_args, list(stanli, pathfinder)) <-
  function(backend, method, ...) {
    list(tol_rel_obj = 0.001, draws = 2000)
  }

S7::method(default_stan_args, list(rstan, gqs)) <-
  function(backend, method, ..., draws = NULL) {
    list(draws = posterior::as_draws_matrix(draws))
  }

# generated quantities for stanli models are run with rstan
S7::method(default_stan_args, list(stanli, gqs)) <-
  function(backend, method, ..., draws = NULL) {
    default_stan_args(rstan(), method, draws = draws)
  }

S7::method(default_stan_args, list(cmdstanr, gqs)) <-
  function(backend, method, ..., draws = NULL) {
    list(fitted_params = draws)
  }
