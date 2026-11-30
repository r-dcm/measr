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
