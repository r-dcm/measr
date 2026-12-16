# InterModel Vigorish for model comparisons

Calculate the InterModel Vigorish (IMV; Domingue et al., 2024, 2025) to
quantify the improvement in the prediction of item responses offered by
one model relative to another. The IMV translates the predictive
accuracy of each model into the weight of a coin with the same level of
uncertainty, and then describes the difference between the models as the
expected winnings of a bet (per dollar wagered) that is placed with
knowledge of the more accurate coin.

## Usage

``` r
imv(
  x,
  ...,
  null_model = "item",
  cv = c("loro", "kfold"),
  folds = 5,
  seed = NULL,
  newdata = NULL,
  missing = NA,
  identifier = NULL,
  model_names = NULL,
  ndraws = NULL,
  refit_args = list(),
  force = FALSE,
  progress = TRUE
)
```

## Arguments

- x:

  A [measrdcm](https://measr.r-dcm.org/dev/reference/dcm_estimate.md)
  object.

- ...:

  Additional
  [measrdcm](https://measr.r-dcm.org/dev/reference/dcm_estimate.md)
  objects to be compared to `x`. All models must be estimated with the
  same data.

- null_model:

  A naive baseline model to compare each model to. Must be `"item"` (the
  default), which predicts each response with the proportion of correct
  responses to the item (i.e., the item p-value), or `NULL` to only
  compare the models provided to `x` and `...`.

- cv:

  The cross-validation strategy used to generate out-of-sample
  predictions when `newdata` is not supplied. Options are `"loro"` (the
  default) for leave-one-response-out predictions or `"kfold"` for
  k-fold cross-validation. See Details.

- folds:

  The number of folds to use when `cv = "kfold"`.

- seed:

  The seed used to assign responses to folds and to refit models when
  `cv = "kfold"`. If `NULL` (the default), the seed from any k-fold
  predictions already stored in the models with
  [`add_criterion()`](https://measr.r-dcm.org/dev/reference/model_evaluation.md)
  is used. Otherwise a random seed is used.

- newdata:

  Optional new data with responses from respondents not included in the
  estimation of the models. If provided, `newdata` should be a data
  frame with 1 row per respondent and 1 column per item. If `NULL` (the
  default), predictions are made for the data used to estimate the
  models, using the cross-validation strategy specified by `cv`.

- missing:

  An `R` expression specifying how missing data in `newdata` is coded
  (e.g., `NA`, `"."`, `-99`, etc.). The default is `NA`.

- identifier:

  Optional. Variable name of a column in `newdata` that contains
  respondent identifiers. `NULL` (the default) indicates that no
  identifiers are present in the data, and row numbers will be used as
  identifiers.

- model_names:

  Names given to each provided model in the comparison output. If `NULL`
  (the default), the names will be parsed from the names of the objects
  passed for comparison.

- ndraws:

  The number of posterior draws used to calculate the predicted
  probabilities. If `NULL` (the default), all draws are used. Ignored
  for models estimated with `method = "optim"`.

- refit_args:

  A list of additional arguments passed to
  [`dcm_estimate()`](https://measr.r-dcm.org/dev/reference/dcm_estimate.md)
  (and on to *Stan*) when models are refit for `cv = "kfold"` (e.g.,
  `list(iter = 1000, chains = 2)`). Models are refit with the same
  specification, method, and backend as the original model, using the
  defaults of
  [`dcm_estimate()`](https://measr.r-dcm.org/dev/reference/dcm_estimate.md)
  for any arguments not specified.

- force:

  If out-of-sample predictions have already been added to the model
  objects with
  [`add_criterion()`](https://measr.r-dcm.org/dev/reference/model_evaluation.md),
  should they be recalculated. Default is `FALSE`.

- progress:

  Should a progress bar be displayed when models are refit for
  `cv = "kfold"`? Default is `TRUE`.

## Value

A [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per model comparison and the following columns:

- `baseline`: The baseline model in the comparison.

- `enhanced`: The enhanced model in the comparison.

- `imv`: The estimated IMV.

- `imv_sd`: Only when `cv = "kfold"`. The standard deviation of the IMV
  across folds.

## Details

For each model, the IMV uses predicted probabilities of a correct
response for every observed response. To calculate the IMV, we first
find the mean log-likelihood of the observed responses given each set of
predictions, and then find the weight, \\w\\, of a coin whose expected
log-likelihood is equal to the mean log-likelihood (Domingue et al.,
2025, Equation 3). The IMV for an enhanced model relative to a baseline
model is then \\(w_1 - w_0) / w_0\\, where \\w_0\\ and \\w_1\\ are the
coin weights for the baseline and enhanced models, respectively.
Positive values indicate that the enhanced model provides better
predictions than the baseline model. IMV values are calculated following
the reference implementation from the authors of the IMV (the imv
package). The IMV is not symmetric. The model provided to `x` is the
baseline model in all of its comparisons. The first model in `...` is
the enhanced model when compared to `x`, and the baseline model when
compared to all other models in `...`, and so on.

Because the IMV is based on the unadjusted likelihood, it will favor
more complex models when calculated with the same data used to estimate
the models. Therefore, the IMV is calculated using out-of-sample
predictions. Three options are available:

- `cv = "loro"`: Leave-one-response-out predictions. Each response is
  predicted using the estimated item parameters and the respondent's
  posterior class probabilities calculated from all of their *other*
  responses. This requires no additional model estimation, but the item
  parameters are still estimated with the response being predicted, so
  the IMV may still slightly favor more complex models.

- `cv = "kfold"`: The "missing response" k-fold cross-validation used by
  Domingue et al. (2024). Responses are divided into `folds` folds, and
  for each fold, the model is refit to the responses in all other folds.
  The responses in the fold are then predicted from the refit model's
  item parameters and the respondent's posterior class probabilities
  based on their responses in the other folds. Folds are stratified by
  respondent and item, so that every respondent and item is included in
  the training data for every fold. The IMV is calculated in each fold
  and averaged, and the standard deviation of the IMV across folds is
  reported as a measure of uncertainty. This is the most rigorous
  option, but requires estimating each model `folds` times.

- `newdata`: Predictions for respondents that were not used to estimate
  the models (e.g., a holdout sample). Each response is predicted using
  the estimated item parameters and the respondent's posterior class
  probabilities calculated from all of their other responses.

For models estimated with a method that results in posterior
distributions (e.g., "mcmc", "variational"), predicted probabilities are
the posterior predictive probabilities (i.e., the mean of the predicted
probability across posterior draws).

Because the IMV is the expected winnings of a bet, values are comparable
across models and data sets. For context, Domingue et al. (2024) found
that predictions from a 1-parameter logistic item response theory model
improved upon predictions from item p-values with an IMV of about 0.1,
and a 2-parameter logistic model improved upon a 1-parameter logistic
model with an IMV of about 0.01.

## Methods

`imv()` is an S7 generic with methods available for the following
classes:

- [`measr::measrdcm`](https://measr.r-dcm.org/dev/reference/measrdcm.md)

## References

Domingue, B. W., Kanopka, K., Kapoor, R., Pohl, S., Chalmers, R. P.,
Rahal, C., & Rhemtulla, M. (2024). The InterModel Vigorish as a lens for
understanding (and quantifying) the value of item response models for
dichotomously coded items. *Psychometrika, 89*(3), 1034-1054.
[doi:10.1007/s11336-024-09977-2](https://doi.org/10.1007/s11336-024-09977-2)

Domingue, B. W., Rahal, C., Faul, J., Freese, J., Kanopka, K., Rigos,
A., Stenhaug, B., & Tripathi, A. S. (2025). The InterModel Vigorish
(IMV) as a flexible and portable approach for quantifying predictive
accuracy with binary outcomes. *PLOS ONE, 20*(3), e0316491.
[doi:10.1371/journal.pone.0316491](https://doi.org/10.1371/journal.pone.0316491)

## Examples

``` r
mdm_dina <- dcm_estimate(
  dcm_specify(
    qmatrix = dcmdata::mdm_qmatrix,
    identifier = "item",
    measurement_model = dina()
  ),
  data = dcmdata::mdm_data,
  identifier = "respondent",
  method = "optim",
  seed = 63277
)

mdm_lcdm <- dcm_estimate(
  dcm_specify(
    qmatrix = dcmdata::mdm_qmatrix,
    identifier = "item",
    measurement_model = lcdm()
  ),
  data = dcmdata::mdm_data,
  identifier = "respondent",
  method = "optim",
  seed = 63277
)

imv(mdm_dina, mdm_lcdm)
#> # A tibble: 3 × 3
#>   baseline enhanced     imv
#>   <chr>    <chr>      <dbl>
#> 1 item     mdm_dina 0.252  
#> 2 item     mdm_lcdm 0.263  
#> 3 mdm_dina mdm_lcdm 0.00878

imv(mdm_dina, mdm_lcdm, cv = "kfold", folds = 2, seed = 1234)
#> Refitting model for k-fold cross-validation ■■■■■■■■■■■■■■■■             …
#> Refitting model for k-fold cross-validation ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■…
#> Refitting model for k-fold cross-validation ■■■■■■■■■■■■■■■■             …
#> Refitting model for k-fold cross-validation ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■…
#> # A tibble: 3 × 4
#>   baseline enhanced     imv imv_sd
#>   <chr>    <chr>      <dbl>  <dbl>
#> 1 item     mdm_dina  0.197  0.0587
#> 2 item     mdm_lcdm  0.101  0.0410
#> 3 mdm_dina mdm_lcdm -0.0802 0.0109
```
