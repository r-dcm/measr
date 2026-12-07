dina_spec <- dcmstan::dcm_specify(
  qmatrix = q_matrix[, -1],
  measurement_model = dina()
)

dino_spec <- dcmstan::dcm_specify(
  qmatrix = q_matrix,
  identifier = "item",
  measurement_model = dino()
)

out <- capture.output(
  suppressMessages(
    rstn_dina <- dcm_estimate(
      dina_spec,
      data = dina_data,
      identifier = "resp_id",
      method = "optim",
      backend = "rstan",
      seed = 63277,
      precompiled = stanmodels$test_dina
    )
  )
)

out <- capture.output(
  suppressMessages(
    rstn_dino <- dcm_estimate(
      dino_spec,
      data = dino_data,
      identifier = "resp_id",
      method = "optim",
      backend = "rstan",
      seed = 63277,
      precompiled = stanmodels$test_dina
    )
  )
)

# Copies with stored respondent estimates, for tests that only need cached
# estimates. Scoring is slow, so reusing these keeps CRAN check time down.
# `rstn_dina` and `rstn_dino` are left without estimates so tests can still
# check that estimates are calculated when they're missing.
rstn_dina_scored <- add_respondent_estimates(rstn_dina)
rstn_dino_scored <- add_respondent_estimates(rstn_dino)
