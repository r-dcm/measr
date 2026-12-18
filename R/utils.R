#' Evaluate an expression without printing output or messages
#'
#' @param expr Expression to be evaluated.
#'
#' @noRd
eval_silent <- function(expr) {
  expr <- substitute(expr)
  envir <- parent.frame()

  out <- try(withr::with_message_sink(nullfile(), eval(expr, envir)))
  if (inherits(out, "try-error")) {
    # try again without suppressing error messages
    out <- eval(expr, envir)
  }
  out
}

#' Determine if code is executed interactively or in pkgdown
#'
#' Used for determining examples that shouldn't be run on CRAN, but can be run
#' for the pkgdown website.
#'
#' @return A logical value indicating whether or not the examples should be run.
#'
#' @export
#' @examples
#' measr_examples()
measr_examples <- function() {
  interactive() || identical(Sys.getenv("IN_PKGDOWN"), "true")
}

#' Check that stanli and its runtime are installed
#'
#' @param call The execution environment to use in error messages.
#'
#' @return `TRUE`, invisibly, if stanli is available. Otherwise an error.
#'
#' @noRd
check_stanli <- function(call = rlang::caller_env()) {
  rlang::check_installed(
    "stanli",
    reason = "to use `backend = \"stanli\"`.",
    call = call
  )

  if (!stanli_runtime_available()) {
    cli::cli_abort(
      c(
        "The stanli runtime library is not installed.",
        i = "Install it with {.run stanli::stanli_install()}."
      ),
      call = call
    )
  }

  invisible(TRUE)
}

#' Check that a supported version of cmdstanr is installed
#'
#' cmdstanr 1.0.0 changed how models are compiled, and measr uses the new
#' interface.
#'
#' @param call The execution environment to use in error messages.
#'
#' @return `TRUE`, invisibly, if cmdstanr is available. Otherwise an error.
#'
#' @noRd
check_cmdstanr <- function(call = rlang::caller_env()) {
  rlang::check_installed(
    "cmdstanr",
    version = "1.0.0",
    reason = "to use `backend = \"cmdstanr\"`.",
    call = call
  )

  invisible(TRUE)
}

#' Collect the models in a model comparison
#'
#' @param x The first model.
#' @param ... Additional models.
#' @param model_names Optional names for the models. If `NULL`, the names are
#'   taken from the arguments.
#' @param x_arg The argument name of `x`, from the comparison method.
#' @param call The execution environment to use in error messages.
#'
#' @return A list with `models` (a list of all models) and `model_names`.
#'
#' @noRd
collect_models <- function(
  x,
  ...,
  model_names = NULL,
  x_arg,
  call = rlang::caller_env()
) {
  dots <- rlang::dots_list(..., .named = TRUE)
  dots_check <- vapply(dots, S7::S7_inherits, logical(1), class = measrdcm)
  if (!all(dots_check)) {
    msg <- paste(
      "{.arg {cli::cli_vec(names(dots)[!dots_check])}} must",
      "{?be a/be a/all be} {.cls measrdcm} object{?s}"
    )
    cli::cli_abort(msg, call = call)
  }
  all_models <- c(list(x), dots)

  check_character(model_names, allow_null = TRUE, call = call)
  if (is.null(model_names)) {
    model_names <- c(x_arg, names(dots))
  } else if (length(model_names) != length(all_models)) {
    rdcmchecks::abort_bad_argument(
      arg = "model_names",
      must = paste0(
        "be of length ",
        length(all_models),
        ", the same as the number of models provided"
      ),
      not = length(model_names),
      call = call
    )
  }

  list(models = all_models, model_names = model_names)
}

#' Clean new response data for an estimated model
#'
#' @param x An estimated model.
#' @param newdata A data frame of new responses, with 1 row per respondent and
#'   1 column per item.
#' @param missing How missing data in `newdata` is coded.
#' @param identifier Optional name of the respondent identifier column.
#' @param call The execution environment to use in error messages.
#'
#' @return The cleaned data, as returned by [rdcmchecks::clean_data()].
#'
#' @noRd
clean_newdata <- function(
  x,
  newdata,
  missing,
  identifier,
  call = rlang::caller_env()
) {
  check_string(identifier, allow_null = TRUE, call = call)
  missing <- rdcmchecks::check_missing(missing, arg = "missing", call = call)
  rdcmchecks::clean_data(
    newdata,
    identifier = identifier,
    missing = missing,
    cleaned_qmatrix = list(
      clean_qmatrix = x@model_spec@qmatrix,
      attribute_names = x@model_spec@qmatrix_meta$attribute_names,
      item_identifier = x@model_spec@qmatrix_meta$item_identifier,
      item_names = x@model_spec@qmatrix_meta$item_names
    ),
    arg_qmatrix = "x",
    valid_names = x@data$item_names,
    arg = "newdata",
    call = call
  )
}

# Wrapped so tests can mock a missing runtime.
stanli_runtime_available <- function() {
  stanli::stanli_available()
}
