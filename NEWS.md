# measr 2.1.1

* measr now works with cmdstanr 1.0.0, which removed the deferred compilation
  that measr relied on. Previously, estimating models with
  `backend = "cmdstanr"` failed with cmdstanr 1.0.0. measr now requires
  cmdstanr 1.0.0 or later for the cmdstanr backend (#108).

* Fixed a compilation error when installing measr from source with RcppEigen
  0.5.0.1-1 and AVX instructions enabled (e.g., on Ubuntu 26.04) (#107).

* `imv()` and `add_criterion()` gain a `progress` argument. Use
  `progress = FALSE` to suppress the progress bar that is displayed while
  models are refit for `cv = "kfold"` (#106).

# measr 2.1.0

## Breaking changes

* `aic()` and `bic()` now use the log-likelihood at the posterior mode for
  models estimated with `method = "optim"`, calculated from the generated
  quantity `log_lik` (#99). Previously, the `rstan` and `cmdstanr` backends
  used the optimizer's objective value, which is the log posterior and
  includes the priors. AIC and BIC values for these models will differ from
  those calculated with earlier versions of measr. Values stored in a saved
  model are not updated automatically; use `force = TRUE` in `aic()` and
  `bic()`, or `add_criterion(overwrite = TRUE)`, to recalculate.

* `reliability()` now returns correct `map_reliability` statistics (#95). These
  values will differ from previous versions. Reliability information stored in
  a saved model is not updated automatically; use
  `add_reliability(overwrite = TRUE)` to recalculate.

  * `kappa_a` and `kappa_c` are now calculated as defined by Johnson & Sinharay
    (2018, Eq. 30). Note that the kappa values reported for the ECPE data in
    that article do not follow Eq. 30, and will not match the values from
    measr.

  * `tetra_a` is now the squared tetrachoric correlation, following Johnson &
    Sinharay (2018).

  * `pc_prime` now uses the attribute prevalence, and no longer depends on the
    `threshold`.

  * Accuracy and consistency statistics are now correct when `threshold` is a
    named vector in a different order than the attributes in the Q-matrix.

## New features

* `dcm_estimate()` can now estimate models with the stanli package, a *Stan*
  interpreter that does not require a C++ toolchain, using
  `backend = "stanli"` (#92). All estimation methods are supported, and all
  post-estimation functions work with stanli models. Generated quantities
  (e.g., for `score()` and `loglik_array()`) are calculated with rstan,
  because stanli does not support standalone generated quantities. With
  `method = "optim"`, stanli's estimated mode includes the Jacobian
  adjustment, so estimates can differ from those found with rstan or cmdstanr.

* New `imv()` calculates the InterModel Vigorish (IMV; Domingue et al., 2024,
  2025) for comparing the predictive accuracy of models (#79). Models are
  compared to each other and to item p-values using out-of-sample predictions
  from leave-one-response-out, k-fold cross-validation (stratified by
  respondent and item), or new respondents. Predictions can be stored with
  `add_criterion(criterion = "imv")` and are reused in later comparisons.

* `measr_extract()` can now extract respondent classifications (#95).

  * `what = "profile_classification"` returns the most likely profile for each
    respondent.

  * `what = "attribute_classification"` returns a binary classification for
    each respondent and attribute, determined by applying a `threshold` to the
    attribute probabilities. The `threshold` can be a single value for all
    attributes or a separate value for each attribute.

## Minor improvements and bug fixes

* measr now requires S7 1.0.0 or later and dcmstan 0.1.1 or later (#90).

* The help pages for S7 generics (e.g., `reliability()`, `score()`,
  `fit_ppmc()`) now list the classes with available methods, and document
  method-specific arguments (#90).

* Examples and tests are updated for loo 2.10.0, where `loo_compare()` returns
  a data frame with a `model` column instead of row names (#91).

* `aic()` and `bic()` now agree across the `rstan` and `cmdstanr` backends for
  models estimated with `method = "optim"`. The number of parameters used for
  the penalty no longer counts `lp__` for models estimated with
  `backend = "cmdstanr"` (#99).

* `bayes_factor()` and `log_mll()` have several improvements (#77, #96).

  * Log marginal likelihoods and Bayes factors are now available for models
    estimated with `backend = "cmdstanr"`, using `method = "mcmc"` or
    `method = "variational"`.

  * `bayes_factor()` now estimates the log marginal likelihood once for each
    model, so that the Bayes factor and the posterior probabilities are based
    on the same estimates.

  * `bayes_factor()` now returns valid posterior probabilities, instead of
    `NaN`, when there are large differences between the models or when
    `prior_prob` is 1.

  * `log_mll()` now works with models estimated with `backend = "rstan"` that
    were loaded from a file in a new *R* session.

  * `log_mll()` now works with models estimated with `method = "variational"`
    and a structural model with a simplex parameter (e.g., `unconstrained()`).
    Previously, the limited precision of the draws written by *Stan* caused an
    error.

* `dcm_estimate()` now recognizes saved *Stan* output files from newer versions
  of cmdstanr, which zero-pad the chain number in file names, when using the
  `file` argument (#91).

* `measr_extract()` now accepts the metrics that are always returned in
  `agreement` when extracting `"classification_reliability"` (`"acc"` and
  `"consist"`) or `"probability_reliability"` (`"i"` and `"bs"`). These do not
  change the output (#95).

* `measr_extract(what = "classification_reliability")` gains a `threshold`
  argument for classifying attributes, and a `force` argument to calculate new
  reliability estimates without altering any results stored in the model
  (#95).

* `measr_extract(what = "probability_reliability")` now returns the point
  biserial reliability index by default, in addition to the informational
  reliability index (#95).

* `reliability()` now includes a `threshold` column in the `map_reliability`
  accuracy and consistency tables, with the threshold used to classify each
  attribute (#95).

* `reliability()`, `add_reliability()`, and
  `measr_extract(what = "classification_reliability")` now warn when the stored
  reliability information was calculated with a different `threshold` than the
  one requested (including the default of 0.5) (#95). The stored results are
  still used, unless recalculation is requested with `force = TRUE` (or
  `overwrite = TRUE` for `add_reliability()`). No warning is issued for
  reliability information stored by previous versions of measr, which did not
  record the `threshold`.

* `score()` now calculates new respondent estimates when `newdata` is
  provided, instead of returning the estimates stored in the model
  (@chenyangsu, #97).

* `score()` now labels respondents in `newdata` with their own identifiers.
  Previously, they were labeled with identifiers from the data used to
  estimate the model (#94).

* `score()` now works when `newdata` contains a single respondent (#94).

* `score()` and `add_respondent_estimates()` now warn when stored respondent
  estimates were calculated with different `probs` than the ones requested
  (#97).

* measr has fewer dependencies. dtplyr, fs, glue, imv, matrixStats, and psych
  are no longer imported, and bridgesampling is now suggested. bridgesampling
  is only needed for `log_mll()`, `bayes_factor()`, and
  `add_criterion(criterion = "log_mll")`, and you will be prompted to install
  it if it is missing.

* `fit_ppmc()` is faster when calculating conditional probabilities
  (`item_fit = "conditional_prob"`).

# measr 2.0.1

* Fix edge case that prevented the use of data with missing
  responses.

* `add_fit()` now automatically saves posterior draws when `method = "ppmc"`.

* `cdi()` now includes the real item identifiers in output.

* `yens_q3()` no longer errors when the pi-matrix contains rvars (#76).

# measr 2.0.0

## Breaking changes

* The S3 parts of measr have been converted to `{S7}`.

* Some of measr's functionality has been decoupled into other packages to allow
  for quicker and easier updates. 
  The generation of *Stan* code and data lists have been moved to `{dcmstan}`.
  Similarly, the example data sets have been moved to `{dcmdata}` to facilitate
  the use of the data across other packages.
  As part of the decoupling, `measr_dcm()` has been deprecated in favor of
  `dcmstan::dcm_specify()` and `dcm_estimate()`.

  ```r
  # old
  my_model <- measr_dcm(
    data = ecpe_data,
    qmatrix = ecpe_qmatrix,
    resp_id = "resp_id",
    item_id = "item_id",
    type = "lcdm",
    attribute_structure = "unconstrained",
    method = "mcmc"
  )
  
  # new
  library(dcmdata)

  my_spec <- dcm_specify(
    qmatrix = ecpe_qmatrix,
    identifier = "item_id",
    measurement_model = lcdm(),
    structural_model = unconstrained()
  )
  my_model <- dcm_estimate(
    dcm_spec = my_spec,
    data = ecpe_data,
    identifier = "resp_id",
    method = "mcmc"
  )
  ```

* `predict()` has been deprecated in favor of `score()`. The functionality is
  the same, but

## New features

* `aic()` and `bic()` have been added for estimating relative model fit for
  models estimated with `method = "optim"` (@JeffreyCHoover, #54).

* `bayes_factor()` has been added for comparing models using Bayes factors. This
  is only available for models estimated with `backend = "rstan"`
  (@JeffreyCHoover, #67).

* Item and attribute discrimination measures can now be calculated with `cdi()`
  (@auburnhimenez34, #63).

* The specified Q-matrix can now be evaluated and compared to other empirical
  Q-matrix specifications using `qmatrix_validation()` (@JeffreyCHoover, #65).

* In `reliability()`, users can now calculate the classification accuracy and
  consistency for different probability classification threshold by specifying
  a `threshold` (#45).

* New estimation methods, `variational()` and `pathfinder()`, have been added to
  support estimation via *Stan's* variational algorithm for approximate
  posterior sampling and the pathfinder variational inference algorithm,
  respectively. Pathfinder is only available when the model is estimated with
  `{cmdstanr}` (#72).

* Local item dependence can now be estimated with `yens_q3()`
  (@JeffreyCHoover, #62).

## Minor improvements and fixes

* Documentation has been updated to ensure examples use
  [Air formatting](https://posit-dev.github.io/air/) to improve accessibility
  (#68).

* `measr_extract()` has been updated to no longer require adding elements to
  a model object before extracting (#73).

# measr 1.0.0

## New documentation

* A new article on model evaluation has been added to the project website (https://measr.r-dcm.org).

* The model estimation article has been updated to use the same (simulated) data set as the model evaluation article.

* More detailed installation instructions have been added to the getting started vignette (#23).

* A case study demonstrating a full DCM-based analysis using data from the ECPE (`?ecpe_data`) has been added to the project website.

## Minor improvements and fixes

* Fixed bug in the LCDM specification of constraints for level-3 and above interaction terms.

* Functions for evaluating estimated models (e.g., `fit_ppmc()`, `reliability()`) no longer recalculate indices if they have previously been saved to the model object. This behavior can be overwritten with `force = TRUE`.

* Updated *Stan* syntax to be compatible with the new array syntax (@andrjohns, #36)

* `get_parameters()` now preserves item identifiers by default. Items can be renamed with numbers (e.g., 1, 2, 3, ...) by setting `rename_item = TRUE`.

* measr now reexports functions from [posterior](https://mc-stan.org/posterior/) for conducting mathematical operations on `posterior::rvar()` objects.

* Respondent estimates are now returned as `posterior::rvar()` objects when not summarized.

# measr 0.3.1

* Added a `NEWS.md` file to track changes to the package.

## New features

* Support for additional model specifications has been added (#10):
  * The compensatory reparameterized unified model (C-RUM) can now be estimated by defining `type = "crum"` in the `measr_dcm()` function.
  * Users can now drop higher order interactions from the loglinear cognitive diagnostic model (LCDM). A new argument for `measr_dcm()`, `max_interaction`, defines the highest order interactions to estimate. For example, `max_interaction = 2` will estimate only intercepts, main effects, and two-way interactions.
  * A new argument to `measr_dcm()`, `attribute_structure` allows users to specified either "unconstrained" relationships between attributes or "independent" attributes.

* Updated prior specifications:
  * Users can now specify a prior distribution for the structural parameters that govern the base rates of class membership (#2).
  * Safeguards were added to warn users when a specified prior is not defined for the chosen DCM sub-type. For example, an error is generated if a prior is defined for a slipping parameter, but the LCDM was chosen as the type of model to be estimated (#1).

## Minor improvements and fixes

* Fixed bug with `backend = "rstan"` where warmup iterations could be more than the total iterations requested by the user if warmup iterations were not also specified (#6).

* Additional specifications were added to `measr_extract()` for extracting results from an estimated model.
