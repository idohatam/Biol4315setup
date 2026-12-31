#' Download a File Using `curl` or `utils::download.file`
#'
#' @param url Character scalar source URL.
#' @param destfile Character scalar destination path.
#'
#' @return Invisibly returns `destfile`.
#'
#' @keywords internal
#' @noRd
default_download_file <- function(url, destfile) {
  if (requireNamespace("curl", quietly = TRUE)) {
    curl::curl_download(url = url, destfile = destfile)
  } else {
    old_opts <- options("timeout")
    on.exit(options(old_opts), add = TRUE)
    cur_timeout <- suppressWarnings(as.numeric(getOption("timeout", 60)))
    if (length(cur_timeout) != 1L || is.na(cur_timeout)) {
      cur_timeout <- 60
    }
    options(timeout = max(cur_timeout, 600))
    status <- utils::download.file(url = url, destfile = destfile, mode = "wb", quiet = TRUE)
    if (!identical(as.integer(status), 0L)) {
      stop(sprintf("utils::download.file() exited with status %s.", status), call. = FALSE)
    }
  }
  invisible(destfile)
}

#' Download and Install Miniforge3 into a Target Prefix
#'
#' Performs a non-interactive Miniforge3 installation (`bash <installer> -b -u -p <prefix>`)
#' using a temporary installer script that is always cleaned up on exit.
#'
#' @param prefix Character scalar target Conda installation prefix. Must not
#'   contain whitespace.
#' @param platform Platform metadata list returned by `resolve_platform()`.
#' @param download_fn Optional download function with signature
#'   `function(url, destfile)`.
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#' @param file_exists_fn Function used to check file existence (default:
#'   `file.exists`).
#' @param is_executable_fn Function used to check executable permissions
#'   (default: `is_executable_file()`).
#' @param show_progress Logical scalar controlling progress `message()` notices
#'   (default: `TRUE`).
#'
#' @return A structured step result list with elements `ok`, `status`, `prefix`,
#'   `conda_bin`, `mamba_bin`, `installed`, `reused`, and `message`.
#'
#' @keywords internal
#' @noRd
install_miniforge <- function(prefix,
                              platform,
                              download_fn = default_download_file,
                              runner = NULL,
                              file_exists_fn = file.exists,
                              is_executable_fn = is_executable_file,
                              show_progress = TRUE) {
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix)) {
    stop("'prefix' must be a single non-empty character string.", call. = FALSE)
  }

  prefix_expanded <- path.expand(prefix)
  if (nchar(prefix_expanded) > 1L) {
    prefix_expanded <- sub("/+$", "", prefix_expanded)
  }

  if (grepl("[[:space:]]", prefix_expanded)) {
    stop(
      sprintf(
        "Conda installation prefix cannot contain whitespace: '%s'. Please supply a path without spaces.",
        prefix_expanded
      ),
      call. = FALSE
    )
  }

  conda_bin <- file.path(prefix_expanded, "bin", "conda")
  mamba_bin <- file.path(prefix_expanded, "bin", "mamba")

  if (isTRUE(file_exists_fn(conda_bin))) {
    has_mamba <- isTRUE(is_executable_fn(mamba_bin))
    return(list(
      ok = TRUE,
      status = "reused",
      prefix = prefix_expanded,
      conda_bin = conda_bin,
      mamba_bin = if (has_mamba) mamba_bin else NA_character_,
      installed = FALSE,
      reused = TRUE,
      message = sprintf("Reusing existing Conda installation at '%s'.", prefix_expanded)
    ))
  }

  installer_url <- platform$installer_url
  if (!is.character(installer_url) || length(installer_url) != 1L ||
      is.na(installer_url) || !nzchar(installer_url)) {
    stop("Platform metadata is missing a valid Miniforge3 'installer_url'.", call. = FALSE)
  }

  dest_file <- tempfile(pattern = "Miniforge3-", fileext = ".sh")
  on.exit(unlink(dest_file, force = TRUE), add = TRUE)

  t_dl <- proc.time()[["elapsed"]]
  emit_progress_notice(
    sprintf("Downloading Miniforge3 installer (%s); this may take a minute...", platform$subdir),
    show_progress = show_progress
  )
  tryCatch(
    download_fn(url = installer_url, destfile = dest_file),
    error = function(e) {
      stop(
        sprintf(
          "Failed to download Miniforge3 installer from '%s': %s",
          installer_url,
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
  emit_progress_notice(
    sprintf("Miniforge3 installer download done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_dl)),
    show_progress = show_progress
  )

  file_size <- if (file.exists(dest_file)) file.info(dest_file)$size else NA_real_
  if (!isTRUE(file_exists_fn(dest_file)) || (!is.na(file_size) && file_size <= 0)) {
    stop(
      sprintf(
        "Miniforge3 installer download did not produce a non-empty file at '%s'.",
        dest_file
      ),
      call. = FALSE
    )
  }

  t_inst <- proc.time()[["elapsed"]]
  emit_progress_notice(
    sprintf("Installing Miniforge3 into '%s'; this may take a few minutes...", prefix_expanded),
    show_progress = show_progress
  )
  res <- run_cmd(
    command = "bash",
    args = c(dest_file, "-b", "-u", "-p", prefix_expanded),
    env = conda_subprocess_env(prefix_expanded),
    runner = runner
  )

  if (!isTRUE(res$ok)) {
    stop(
      sprintf(
        "Miniforge3 installation failed (exit status %d).\nCaptured output tail:\n%s",
        res$status,
        format_cmd_output_tail(res$output)
      ),
      call. = FALSE
    )
  }

  if (!isTRUE(file_exists_fn(conda_bin))) {
    stop(
      sprintf(
        "Miniforge3 installer exited 0, but expected executable '%s' was not found.\nCaptured output tail:\n%s",
        conda_bin,
        format_cmd_output_tail(res$output)
      ),
      call. = FALSE
    )
  }

  has_mamba <- isTRUE(is_executable_fn(mamba_bin))
  emit_progress_notice(
    sprintf(
      "Miniforge3 installed successfully at '%s' (done in %s).",
      prefix_expanded,
      format_elapsed(proc.time()[["elapsed"]] - t_inst)
    ),
    show_progress = show_progress
  )

  list(
    ok = TRUE,
    status = "installed",
    prefix = prefix_expanded,
    conda_bin = conda_bin,
    mamba_bin = if (has_mamba) mamba_bin else NA_character_,
    installed = TRUE,
    reused = FALSE,
    message = sprintf("Miniforge3 installed successfully at '%s'.", prefix_expanded)
  )
}
