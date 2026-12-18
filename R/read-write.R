write_measrfit <- function(model, file) {
  file_path <- normalize_dir(dirname(file))
  file_name <- basename(file)

  if (S7::S7_inherits(model@backend, cmdstanr)) {
    cur_files <- model@model$output_files()

    if (!saved_output_files(cur_files, file_path, file_name)) {
      model@model$save_output_files(
        dir = file_path,
        basename = tools::file_path_sans_ext(file_name),
        timestamp = FALSE,
        random = FALSE
      )
    }
  }
  saveRDS(
    model,
    file = set_file_ext(file.path(file_path, file_name), "rds")
  )
}

# Check whether cmdstanr output files have already been saved as
# `{file_path}/{basename}-{id}.csv`. cmdstanr uses zero-padded ids (e.g.,
# `-01.csv`), but models saved with versions of cmdstanr before 0.9.0.9002 use
# unpadded ids (e.g., `-1.csv`), so match any numeric id.
saved_output_files <- function(cur_files, file_path, file_name) {
  if (rlang::is_empty(cur_files)) {
    return(FALSE)
  }

  prefix <- paste0(tools::file_path_sans_ext(file_name), "-")
  cur_names <- basename(cur_files)
  ids <- substring(cur_names, nchar(prefix) + 1)

  all(
    normalize_dir(dirname(cur_files)) == normalize_dir(file_path),
    startsWith(cur_names, prefix),
    grepl("^[0-9]+\\.csv$", ids)
  )
}

read_measrfit <- function(file) {
  file <- check_file(file)
  mod <- readRDS(file)

  mod
}

check_previous_fit <- function(
  file,
  dcm_spec,
  clean_data,
  stan_mthd,
  stan_bknd
) {
  prev <- read_measrfit(file)

  check <- all(
    identical(prev@model_spec@qmatrix, dcm_spec@qmatrix),
    S7::S7_inherits(
      dcm_spec@measurement_model,
      S7::S7_class(prev@model_spec@measurement_model)
    ),
    S7::S7_inherits(
      dcm_spec@structural_model,
      S7::S7_class(prev@model_spec@structural_model)
    ),
    identical(
      dcmstan::prior_tibble(prev@model_spec@priors),
      dcmstan::prior_tibble(dcm_spec@priors)
    ),
    identical(prev@data, clean_data),
    S7::S7_inherits(stan_mthd, S7::S7_class(prev@method)),
    S7::S7_inherits(stan_bknd, S7::S7_class(prev@backend))
  )

  if (check) {
    return(prev)
  } else {
    return(NULL)
  }
}
