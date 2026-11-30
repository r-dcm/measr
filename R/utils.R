#' Evaluate an expression without printing output or messages
#'
#' @param expr Expression to be evaluated.
#'
#' @noRd
eval_silent <- function(expr) {
  expr <- substitute(expr)
  envir <- parent.frame()

  try_out <- try(utils::capture.output(
    out <- eval(expr, envir),
    type = "message"
  ))
  if (methods::is(try_out, "try-error")) {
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

# Wrapped so tests can mock a missing runtime.
stanli_runtime_available <- function() {
  stanli::stanli_available()
}
