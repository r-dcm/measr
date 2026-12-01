# compile stan model -----------------------------------------------------------
stan_model <- S7::new_generic(
  "stan_model",
  "backend",
  function(backend, code, ...) {
    S7::S7_dispatch()
  }
)

S7::method(stan_model, rstan) <-
  function(backend, code, ..., precompiled = NULL) {
    if (!is.null(precompiled)) {
      return(precompiled)
    }

    withr::with_output_sink(
      nullfile(),
      eval_silent(rstan::stan_model(model_code = code))
    )
  }

S7::method(stan_model, cmdstanr) <- function(backend, code, ...) {
  compiled_model <- cmdstanr::cmdstan_model(
    cmdstanr::write_stan_file(code),
    compile = FALSE
  )

  if (cmdstanr::cmdstan_version() >= "2.29.0") {
    compiled_model$format(
      canonicalize = list("deprecations", "braces", "parentheses"),
      overwrite_file = TRUE,
      quiet = TRUE,
      backup = FALSE
    )
  }

  compiled_model <- eval_silent(compiled_model$compile(quiet = TRUE))
  compiled_model
}

# stanli binds the data when the model is built, so `model_args` must include
# `data`, as well as any other arguments for `stanli::stanli_model()`.
S7::method(stan_model, stanli) <- function(backend, code, ..., model_args) {
  eval_silent(
    do.call(stanli::stanli_model, c(list(code = code), model_args))
  )
}


# identify stan estimation function --------------------------------------------
stan_function <- S7::new_generic("stan_function", c("backend", "method"))

S7::method(stan_function, list(rstan, mcmc)) <-
  function(backend, method, ...) {
    rstan::sampling
  }
S7::method(stan_function, list(rstan, optim)) <-
  function(backend, method, ...) {
    rstan::optimizing
  }
S7::method(stan_function, list(rstan, variational)) <-
  function(backend, method, ...) {
    rstan::vb
  }
S7::method(stan_function, list(rstan, gqs)) <-
  function(backend, method, ...) {
    rstan::gqs
  }

S7::method(stan_function, list(cmdstanr, mcmc)) <-
  function(backend, method, ..., compiled_model = NULL) {
    compiled_model$sample
  }
S7::method(stan_function, list(cmdstanr, optim)) <-
  function(backend, method, ..., compiled_model = NULL) {
    compiled_model$optimize
  }
S7::method(stan_function, list(cmdstanr, variational)) <-
  function(backend, method, ..., compiled_model = NULL) {
    compiled_model$variational
  }
S7::method(stan_function, list(cmdstanr, pathfinder)) <-
  function(backend, method, ..., compiled_model = NULL) {
    compiled_model$pathfinder
  }
S7::method(stan_function, list(cmdstanr, gqs)) <-
  function(backend, method, ..., compiled_model = NULL) {
    compiled_model$generate_quantities
  }

S7::method(stan_function, list(stanli, mcmc)) <-
  function(backend, method, ..., compiled_model = NULL) {
    stanli_runner(stanli::sample_model, compiled_model)
  }
S7::method(stan_function, list(stanli, optim)) <-
  function(backend, method, ..., compiled_model = NULL) {
    stanli_runner(stanli::optimize_model, compiled_model)
  }
S7::method(stan_function, list(stanli, variational)) <-
  function(backend, method, ..., compiled_model = NULL) {
    stanli_runner(stanli::variational_model, compiled_model)
  }
S7::method(stan_function, list(stanli, pathfinder)) <-
  function(backend, method, ..., compiled_model = NULL) {
    stanli_runner(stanli::pathfinder_model, compiled_model)
  }

# Run a stanli algorithm on a compiled model. The live model is an external
# pointer that cannot be saved with `saveRDS()`, and nothing in measr needs it
# after estimation, so it is dropped. That way a fitted model behaves the same
# whether or not it has been saved and reloaded.
stanli_runner <- function(fn, compiled_model) {
  force(fn)
  force(compiled_model)
  function(...) {
    fit <- fn(compiled_model, ...)
    fit$model <- NULL
    fit
  }
}


# final stan calls -------------------------------------------------------------
stan_call <- S7::new_generic(
  "stan_call",
  c("backend", "method"),
  function(backend, method, code, args, ...) {
    S7::S7_dispatch()
  }
)

S7::method(stan_call, list(rstan, stanmethod)) <-
  function(backend, method, code, args, ..., precompiled = NULL) {
    args$object <- stan_model(
      backend = backend,
      code = code,
      precompiled = precompiled
    )
    fit_func <- stan_function(backend = backend, method = method)

    list(call_function = fit_func, args = args)
  }

S7::method(stan_call, list(cmdstanr, stanmethod)) <-
  function(backend, method, code, args, ...) {
    compiled_model <- stan_model(backend = backend, code = code)
    fit_func <- stan_function(
      backend = backend,
      method = method,
      compiled_model = compiled_model
    )

    list(call_function = fit_func, args = args)
  }

# stanli cannot run generated quantities for an existing set of draws, so the
# precompiled rstan models are used instead.
S7::method(stan_call, list(stanli, gqs)) <-
  function(backend, method, code, args, ..., precompiled = NULL) {
    stan_call(
      backend = rstan(),
      method = method,
      code = code,
      args = args,
      precompiled = precompiled
    )
  }

S7::method(stan_call, list(stanli, stanmethod)) <-
  function(backend, method, code, args, ...) {
    # Arguments for building the model (including `data`) go to
    # `stanli::stanli_model()`. The rest go to the estimation function. The
    # seed is used for both.
    model_arg_names <- setdiff(
      names(formals(stanli::stanli_model)),
      c("file", "code", "mir")
    )
    model_args <- args[intersect(names(args), model_arg_names)]
    run_args <- args[setdiff(names(args), setdiff(model_arg_names, "seed"))]

    compiled_model <- stan_model(
      backend = backend,
      code = code,
      model_args = model_args
    )
    fit_func <- stan_function(
      backend = backend,
      method = method,
      compiled_model = compiled_model
    )

    list(call_function = fit_func, args = run_args)
  }


# generated quantities ---------------------------------------------------------
# Run the generated quantities for an estimated model.
#
# `quantities` is a list of arguments for `dcmstan::generated_quantities()`, and
# `precompiled` is the matching precompiled rstan model (`stanmodels$gqs_*`).
run_gqs <- function(model, draws, data, quantities, precompiled = NULL) {
  stan_args <- default_stan_args(model@backend, gqs(), draws = draws)
  stan_args$data <- data

  stan_function_call <- stan_call(
    backend = model@backend,
    method = gqs(),
    code = dcmstan::stan_code(
      do.call(dcmstan::generated_quantities, quantities)
    ),
    args = stan_args,
    precompiled = precompiled
  )
  withr::with_output_sink(
    nullfile(),
    do.call(stan_function_call$call_function, stan_function_call$args)
  )
}
