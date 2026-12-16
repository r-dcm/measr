skip_if_not(identical(Sys.getenv("NOT_CRAN"), "true"), "No stanli on CRAN")
skip_if_no_stanli()

mdm_lcdm_spec <- dcm_specify(
  qmatrix = dcmdata::mdm_qmatrix,
  identifier = "item",
  measurement_model = lcdm(),
  structural_model = unconstrained(),
  priors = c(
    prior(uniform(-15, 15), type = "intercept"),
    prior(uniform(0, 15), type = "maineffect")
  )
)
mdm_dina_spec <- dcm_specify(
  qmatrix = dcmdata::mdm_qmatrix,
  identifier = "item",
  measurement_model = dina(),
  structural_model = independent(),
  priors = c(
    prior(beta(5, 17), type = "slip"),
    prior(beta(5, 17), type = "guess")
  )
)

out <- capture.output(
  suppressWarnings(suppressMessages({
    stli_mdm_lcdm <- dcm_estimate(
      mdm_lcdm_spec,
      data = dcmdata::mdm_data,
      identifier = "respondent",
      method = "mcmc",
      backend = "stanli",
      seed = 63277,
      warmup = 1000,
      samples = 500,
      chains = 2,
      refresh = 0
    )
    stli_mdm_dina <- dcm_estimate(
      mdm_dina_spec,
      data = dcmdata::mdm_data,
      identifier = "respondent",
      method = "variational",
      backend = "stanli",
      seed = 63277,
      draws = 1000,
      refresh = 0
    )
    stli_mdm_path <- dcm_estimate(
      mdm_lcdm_spec,
      data = dcmdata::mdm_data,
      identifier = "respondent",
      method = "pathfinder",
      backend = "stanli",
      seed = 63277,
      draws = 1000
    )
    # `dina_spec` and `dina_data` are created in setup.R
    stli_dina <- dcm_estimate(
      dina_spec,
      data = dina_data,
      identifier = "resp_id",
      method = "optim",
      backend = "stanli",
      seed = 63277
    )
  }))
)

# estimation -------------------------------------------------------------------
test_that("stanli models are estimated", {
  models <- list(stli_mdm_lcdm, stli_mdm_dina, stli_mdm_path, stli_dina)
  for (model in models) {
    expect_s7_class(model, measrdcm)
    expect_s7_class(model@backend, stanli)
    expect_null(model@model$model)
    expect_equal(
      names(model@version),
      c("R", "R-measr", "R-stanli", "stanli-build")
    )
  }

  expect_s3_class(stli_mdm_lcdm@model, "stanli_fit")
  expect_s3_class(stli_mdm_dina@model, "stanli_fit")
  expect_s3_class(stli_mdm_path@model, "stanli_fit")
  expect_type(stli_dina@model, "list")

  expect_identical(stli_mdm_lcdm@algorithm, "NUTS")
  expect_identical(stli_mdm_dina@algorithm, "meanfield")
  expect_identical(stli_mdm_path@algorithm, "pathfinder")
  expect_identical(stli_dina@algorithm, "lbfgs")
})

test_that("stanli arguments are passed through", {
  expect_identical(stli_mdm_lcdm@model$chains, 2L)
  expect_equal(stli_mdm_lcdm@model$samples, 500)
  expect_equal(stli_mdm_lcdm@model$warmup, 1000)
  expect_equal(stli_mdm_lcdm@model$delta, 0.95)
})

test_that("missing stanli runtime errors", {
  local_mocked_bindings(stanli_runtime_available = function() FALSE)
  expect_error(
    dcm_estimate(
      mdm_lcdm_spec,
      data = dcmdata::mdm_data,
      identifier = "respondent",
      method = "optim",
      backend = "stanli"
    ),
    "stanli runtime library is not installed"
  )
})

test_that("measrfit validator errors for stanli models", {
  expect_error(
    measrfit(backend = stanli(), method = optim(), model = "a"),
    "@model must be a list returned by"
  )
  expect_error(
    measrfit(backend = stanli(), method = mcmc(), model = list()),
    "@model must be a .*stanli_fit.* object"
  )
  expect_error(
    measrfit(backend = stanli(), method = mcmc(), model = stli_dina@model),
    "@model must be a .*stanli_fit.* object"
  )
})

# draws ------------------------------------------------------------------------
test_that("as_draws works", {
  expect_s3_class(as_draws(stli_mdm_lcdm), "draws_array")
  expect_s3_class(as_draws(stli_dina), "draws_array")
  expect_s3_class(posterior::as_draws_array(stli_mdm_lcdm), "draws_array")
  expect_s3_class(posterior::as_draws_df(stli_mdm_dina), "draws_df")
  expect_s3_class(posterior::as_draws_list(stli_mdm_path), "draws_list")
  expect_s3_class(posterior::as_draws_matrix(stli_mdm_lcdm), "draws_matrix")
  expect_s3_class(posterior::as_draws_rvars(stli_mdm_lcdm), "draws_rvars")

  expect_equal(posterior::ndraws(as_draws(stli_mdm_lcdm)), 1000)
  expect_equal(posterior::nchains(as_draws(stli_mdm_lcdm)), 2)
  expect_equal(posterior::ndraws(as_draws(stli_dina)), 1)
})

test_that("get_draws works as expected", {
  test_draws <- get_draws(stli_mdm_lcdm)
  expect_s3_class(test_draws, "draws_array")
  expect_equal(posterior::ndraws(test_draws), 1000)
  expect_equal(posterior::variables(test_draws)[1], "lp__")
  expect_false("accept_stat__" %in% posterior::variables(test_draws))

  # same variables as the cmdstanr draws, which are tested in test-mcmc.R
  expect_equal(posterior::nvariables(test_draws), 21)

  approx_draws <- get_draws(stli_mdm_path)
  expect_contains(posterior::variables(approx_draws), c("lp__", "lp_approx__"))

  test_draws <- get_draws(stli_mdm_lcdm, vars = c("log_Vc", "pi"), ndraws = 750)
  expect_equal(posterior::ndraws(test_draws), 750)
  expect_equal(posterior::nvariables(test_draws), 10)
  pi_draws <- posterior::subset_draws(test_draws, variable = "pi")
  expect_true(all(pi_draws > 0 & pi_draws < 1))

  optim_draws <- get_draws(stli_dina, vars = c("log_Vc", "pi"))
  expect_equal(posterior::ndraws(optim_draws), 1)
  expect_false("lp__" %in% posterior::variables(get_draws(stli_dina)))
})

# extracts ---------------------------------------------------------------------
test_that("parameter extracts work", {
  lcdm_pimat <- measr_extract(stli_mdm_lcdm, "pi_matrix")
  expect_equal(dim(lcdm_pimat), c(4, 3))
  expect_true(all(vapply(lcdm_pimat[, -1], posterior::is_rvar, logical(1))))
  expect_true(all(vapply(lcdm_pimat[, -1], \(x) !any(is.na(x)), logical(1))))

  dina_pvals <- measr_extract(stli_mdm_dina, "exp_pvalues")
  expect_equal(dim(dina_pvals), c(4, 4))

  lcdm_br <- measr_extract(stli_mdm_path, "attribute_base_rate")
  expect_equal(colnames(lcdm_br), names(dcmdata::mdm_qmatrix[, -1]))

  item_param <- measr_extract(stli_dina, "item_param")
  expect_equal(nrow(item_param), nrow(q_matrix) * 2)
  expect_true(posterior::is_rvar(item_param$estimate))
  strc_param <- measr_extract(stli_dina, "strc_param")
  expect_true(is.numeric(strc_param$estimate))
  expect_equal(sum(strc_param$estimate), 1, tolerance = 1e-6)
})

test_that("every extract works on a fully evaluated model", {
  suppressWarnings(
    full_model <- stli_mdm_lcdm |>
      add_respondent_estimates() |>
      add_fit(
        method = c("m2", "ppmc"),
        model_fit = "raw_score",
        item_fit = c("conditional_prob", "odds_ratio", "pvalue"),
        return_draws = 50
      ) |>
      add_criterion(c("loo", "waic")) |>
      add_reliability()
  )

  all_extracts <- c(
    "prior",
    "classes",
    "item_param",
    "strc_param",
    "attribute_base_rate",
    "pi_matrix",
    "exp_pvalues",
    "class_prob",
    "attribute_prob",
    "profile_classification",
    "attribute_classification",
    "m2",
    "rmsea",
    "srmsr",
    "ppmc_raw_score",
    "ppmc_conditional_prob",
    "ppmc_conditional_prob_flags",
    "ppmc_odds_ratio",
    "ppmc_odds_ratio_flags",
    "ppmc_pvalue",
    "ppmc_pvalue_flags",
    "loo",
    "waic",
    "pattern_reliability",
    "classification_reliability",
    "probability_reliability"
  )
  for (what in all_extracts) {
    expect_no_error(measr_extract(full_model, what), message = what)
  }
})

# log-likelihood and information criteria --------------------------------------
test_that("loglik is calculated correctly", {
  log_lik <- loglik_array(stli_mdm_lcdm)
  expect_s3_class(log_lik, "draws_array")
  # generated quantities are run with rstan, which merges the chains
  expect_equal(posterior::ndraws(log_lik), 1000)
  expect_equal(posterior::nvariables(log_lik), nrow(dcmdata::mdm_data))

  # expected value from 2-class LCA fit in Mplus, as in test-mcmc.R
  expect_equal(loglik(stli_mdm_lcdm), -331.764, tolerance = 1.000)
})

test_that("loo and waic work", {
  suppressWarnings({
    expect_s3_class(loo(stli_mdm_lcdm), "psis_loo")
    expect_s3_class(waic(stli_mdm_lcdm), "waic")
    expect_s3_class(loo(stli_mdm_dina), "psis_loo")
  })

  expect_loo_compare(
    suppressWarnings(
      loo_compare(stli_mdm_lcdm, stli_mdm_dina, criterion = "loo")
    ),
    c("stli_mdm_lcdm", "stli_mdm_dina"),
    "loo"
  )

  err <- rlang::catch_cnd(loo(stli_dina))
  expect_match(err$message, "supports posterior distributions")
})

test_that("aic and bic use the generated quantities log-likelihood", {
  num_params <- 55
  n <- nrow(dina_data)
  log_lik <- sum(loglik_array(stli_dina))

  expect_equal(loglik(stli_dina), log_lik)
  expect_equal(aic(stli_dina), (-2 * log_lik) + (2 * num_params))
  expect_equal(bic(stli_dina), (-2 * log_lik) + (log(n) * num_params))

  # the mode includes the Jacobian adjustment, so the log-likelihood is close
  # to, but not the same as, the log-likelihood at the rstan mode (-8167.13)
  expect_equal(log_lik, -8167.13, tolerance = 0.001)

  stored <- add_criterion(stli_dina, c("aic", "bic"))
  expect_identical(measr_extract(stored, "aic"), aic(stli_dina))
  expect_identical(measr_extract(stored, "bic"), bic(stli_dina))
})

test_that("log_mll and bayes_factor work", {
  skip_if_not_installed("bridgesampling")
  # proposal draws outside the uniform prior bounds have infinite log density
  lcdm_mll <- suppressWarnings(log_mll(stli_mdm_lcdm))
  expect_type(lcdm_mll, "double")
  expect_length(lcdm_mll, 1)
  expect_true(is.finite(lcdm_mll))

  dina_mll <- suppressWarnings(log_mll(stli_mdm_dina))
  expect_true(is.finite(dina_mll))

  bf <- suppressWarnings(bayes_factor(stli_mdm_lcdm, stli_mdm_dina))
  expect_s3_class(bf, "tbl_df")
  expect_equal(nrow(bf), 1)

  err <- rlang::catch_cnd(log_mll(stli_dina))
  expect_match(err$message, "must be a model estimated with")
})

# model fit --------------------------------------------------------------------
test_that("ppmc works", {
  test_ppmc <- fit_ppmc(
    stli_mdm_lcdm,
    ndraws = 500,
    return_draws = 100,
    model_fit = "raw_score",
    item_fit = c("conditional_prob", "odds_ratio", "pvalue")
  )
  expect_equal(
    names(test_ppmc),
    c(
      "ppmc_raw_score",
      "ppmc_conditional_prob",
      "ppmc_odds_ratio",
      "ppmc_pvalue"
    )
  )
  expect_equal(nrow(test_ppmc$ppmc_raw_score$rawscore_samples[[1]]), 100)
  expect_equal(nrow(test_ppmc$ppmc_conditional_prob), 8L)
  expect_equal(nrow(test_ppmc$ppmc_odds_ratio), 6L)
  expect_equal(nrow(test_ppmc$ppmc_pvalue), 4L)

  path_ppmc <- fit_ppmc(stli_mdm_path, model_fit = "raw_score", item_fit = NULL)
  expect_equal(names(path_ppmc), "ppmc_raw_score")
})

test_that("m2 works", {
  m2 <- fit_m2(stli_dina, ci = 0.8)
  expect_equal(m2$df, 155)
  expect_equal(m2$m2, 145.1535, tolerance = 0.1)
  expect_true(dplyr::between(m2$pval, 0, 1))

  m2_mcmc <- fit_m2(stli_mdm_lcdm)
  expect_true(is.finite(m2_mcmc$m2))
})

# reliability and scores -------------------------------------------------------
test_that("reliability works", {
  reli <- reliability(stli_mdm_lcdm, threshold = 0.5)
  expect_equal(
    names(reli),
    c("pattern_reliability", "map_reliability", "eap_reliability")
  )
  expect_equal(reli$map_reliability$accuracy$attribute, "multiplication")

  optim_reli <- reliability(stli_dina)
  expect_equal(optim_reli$eap_reliability$attribute, paste0("att", 1:4))
})

test_that("respondent probabilities are correct", {
  mdm_preds <- score(
    stli_mdm_lcdm,
    newdata = dcmdata::mdm_data,
    identifier = "respondent",
    summary = TRUE
  )
  expect_equal(
    colnames(mdm_preds$class_probabilities),
    c("respondent", "class", "probability", "2.5%", "97.5%")
  )
  expect_equal(
    nrow(mdm_preds$class_probabilities),
    nrow(dcmdata::mdm_data) * 2
  )

  mdm_full_preds <- score(stli_mdm_lcdm, summary = FALSE)
  expect_equal(
    colnames(mdm_full_preds$class_probabilities),
    c("respondent", "[0]", "[1]")
  )
  expect_true(posterior::is_rvar(mdm_full_preds$class_probabilities$`[0]`))

  scored <- add_respondent_estimates(stli_mdm_lcdm)
  expect_equal(scored@respondent_estimates, mdm_preds)

  optim_preds <- score(stli_dina)
  expect_equal(
    nrow(optim_preds$attribute_probabilities),
    nrow(dina_data) * 4
  )
})

test_that("q-matrix validation, Yen's Q3, and cdi work", {
  qmat_valid <- qmatrix_validation(stli_dina)
  expect_equal(nrow(qmat_valid), nrow(q_matrix))
  expect_equal(
    names(qmat_valid),
    c(
      "item_id",
      "original_specification",
      "original_pvaf",
      "empirical_specification",
      "empirical_pvaf"
    )
  )

  q3 <- yens_q3(add_respondent_estimates(stli_mdm_dina))
  expect_equal(names(q3), c("item_1", "item_2", "resid_corr", "flag"))
  expect_equal(nrow(q3), 6)

  discrim <- cdi(stli_dina)
  expect_equal(
    names(discrim),
    c("item_discrimination", "test_discrimination")
  )
  expect_equal(nrow(discrim$item_discrimination), nrow(q_matrix))
})

# saving and reloading ---------------------------------------------------------
test_that("stanli models can be saved and reloaded", {
  file <- withr::local_tempfile(fileext = ".rds")

  out <- capture.output(
    suppressMessages(
      saved <- dcm_estimate(
        mdm_lcdm_spec,
        data = dcmdata::mdm_data,
        identifier = "respondent",
        method = "mcmc",
        backend = "stanli",
        seed = 63277,
        warmup = 500,
        samples = 250,
        chains = 2,
        refresh = 0,
        file = file
      )
    )
  )
  expect_true(file.exists(file))

  reloaded <- dcm_estimate(
    mdm_lcdm_spec,
    data = dcmdata::mdm_data,
    identifier = "respondent",
    method = "mcmc",
    backend = "stanli",
    file = file
  )
  expect_identical(as_draws(reloaded), as_draws(saved))
  expect_identical(
    score(reloaded, summary = FALSE)$class_probabilities$respondent,
    score(saved, summary = FALSE)$class_probabilities$respondent
  )
  expect_equal(loglik(reloaded), loglik(saved))
  expect_s3_class(loo(reloaded), "psis_loo")
  if (rlang::is_installed("bridgesampling")) {
    expect_true(is.finite(suppressWarnings(log_mll(reloaded))))
  }

  # a changed backend triggers a refit
  prev <- read_measrfit(file)
  expect_s7_class(prev@backend, stanli)
  expect_false(
    is.null(check_previous_fit(
      file,
      dcm_spec = mdm_lcdm_spec,
      clean_data = saved@data,
      stan_mthd = mcmc(),
      stan_bknd = stanli()
    ))
  )
  expect_null(
    check_previous_fit(
      file,
      dcm_spec = mdm_lcdm_spec,
      clean_data = saved@data,
      stan_mthd = mcmc(),
      stan_bknd = rstan()
    )
  )
})
