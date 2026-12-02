check_file <- function(
  x,
  create_dir = FALSE,
  check_file = TRUE,
  ext = NULL,
  allow_null = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (allow_null && is.null(x)) {
    return(character())
  }

  directory <- dirname(x)
  if (!dir.exists(directory) && !create_dir) {
    rdcmchecks::abort_bad_argument(
      arg = arg,
      must = "be an existing directory",
      call = call
    )
  } else if (!dir.exists(directory) && create_dir) {
    dir.create(directory, recursive = TRUE)
  }

  if (!is.null(ext)) {
    x <- set_file_ext(x, ext = ext)
  }

  if (check_file && !file.exists(x)) {
    rdcmchecks::abort_bad_argument(
      arg = arg,
      must = "be an existing file",
      call = call
    )
  }

  return(x)
}

# Replace the extension of a file path (or add one if there is none)
set_file_ext <- function(x, ext) {
  paste0(tools::file_path_sans_ext(x), ".", sub("^\\.", "", ext))
}

# Absolute path to a directory, with forward slashes, so paths to the same
# directory can be compared
normalize_dir <- function(x) {
  normalizePath(x, winslash = "/", mustWork = FALSE)
}
