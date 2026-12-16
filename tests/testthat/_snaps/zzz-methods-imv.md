# folds are repaired for sparse respondents and items

    Code
      imv_folds(too_sparse, k = 3, seed = 1)
    Condition
      Error:
      ! All items must have at least 2 observed responses for k-fold cross-validation, but "item_20" does not.

# imv errors are informative

    Code
      imv(rstn_dina, rstn_dino)
    Condition
      Error in `imv()`:
      ! All models must be estimated with the same data to calculate the IMV, but "rstn_dino" was estimated with different data than "rstn_dina".
    Code
      imv(rstn_dina, null_model = NULL)
    Condition
      Error in `imv()`:
      ! At least two models must be provided to calculate the IMV when `null_model` is `NULL`.
    Code
      imv(rstn_dina, dino_on_dina, model_names = "dina")
    Condition
      Error in `imv()`:
      ! `model_names` must be of length 2, the same as the number of models provided; not 1
    Code
      imv(rstn_dina, "dino")
    Condition
      Error in `imv()`:
      ! `"dino"` must be a <measrdcm> object
    Code
      imv(rstn_dina, newdata = dina_data, cv = "kfold")
    Condition
      Error in `imv()`:
      ! `newdata` cannot be used with `cv = "kfold"`.
    Code
      imv(rstn_dina, null_model = "overall")
    Condition
      Error in `imv()`:
      ! `null_model` must be one of "item", not "overall".
    Code
      imv(rstn_dina, cv = "kfold", folds = 1)
    Condition
      Error in `imv()`:
      ! `folds` must be a whole number larger than or equal to 2, not the number 1.
    Code
      imv(rstn_dina, cv = "kfold", refit_args = list(1))
    Condition
      Error in `imv()`:
      ! `refit_args` must be a named list
    Code
      imv(rstn_dina, cv = "kfold", refit_args = list(seed = 1, data = dina_data))
    Condition
      Error in `imv()`:
      ! `refit_args` must not include `seed` and `data`.
      i Models are refit with the specification, data, method, and backend of the original model, using `seed` for the refits.
    Code
      add_criterion(rstn_dina, "imv", cv = "kfold", refit_args = list(file = "f"))
    Condition
      Error in `add_criterion()`:
      ! `refit_args` must not include `file`.
      i Models are refit with the specification, data, method, and backend of the original model, using `seed` for the refits.
    Code
      imv(rstn_dina, cv = "kfold", refit_args = list(progress = FALSE))
    Condition
      Error in `imv()`:
      ! `refit_args` must not include `progress`.
      i Models are refit with the specification, data, method, and backend of the original model, using `seed` for the refits.
      i Use the `progress` argument to control the progress bar.
    Code
      imv(rstn_dina, progress = "no")
    Condition
      Error in `imv()`:
      ! `progress` must be `TRUE` or `FALSE`, not the string "no".
    Code
      add_criterion(rstn_dina, "imv", progress = NA)
    Condition
      Error in `add_criterion()`:
      ! `progress` must be `TRUE` or `FALSE`, not `NA`.

