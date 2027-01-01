#' Download a File Using `curl` or `utils::download.file` with Bounded Retries
#'
#' Downloads `url` to `destfile` with bounded exponential-backoff retries,
#' deleting partial downloads before retrying. When `use_curl_pkg = TRUE`,
#' configures explicit connect and low-speed stall timeouts on a `curl` handle;
#' otherwise falls back to `utils::download.file()` with a 600-second timeout
#' floor.
#'
#' @param url Character scalar source URL.
#' @param destfile Character scalar destination path.
#' @param max_attempts Positive integer scalar total download attempts
#'   (default: `3L`, i.e. 1 initial try + 2 retries).
#' @param backoff_base Non-negative numeric scalar base delay in seconds for
#'   exponential backoff `backoff_base * 2^(attempt - 1)` (default: `2`).
#' @param connect_timeout Positive integer scalar `curl` connect timeout in
#'   seconds (default: `30L`).
#' @param low_speed_limit Positive integer scalar `curl` minimum transfer rate
#'   in bytes/second before triggering a stall abort (default: `1024L`).
#' @param low_speed_time Positive integer scalar `curl` stall duration in
#'   seconds below `low_speed_limit` before aborting (default: `60L`).
#' @param use_curl_pkg Logical scalar indicating whether to use the `curl` R
#'   package when available (default: `requireNamespace("curl", quietly = TRUE)`).
#' @param sleep_fn Function called between retries with delay in seconds
#'   (default: `Sys.sleep`).
#'
#' @return Invisibly returns `destfile`.
#'
#' @keywords internal
#' @noRd
default_download_file <- function(url,
                                  destfile,
                                  max_attempts = 3L,
                                  backoff_base = 2,
                                  connect_timeout = 30L,
                                  low_speed_limit = 1024L,
                                  low_speed_time = 60L,
                                  use_curl_pkg = requireNamespace("curl", quietly = TRUE),
                                  sleep_fn = Sys.sleep) {
  if (!is.numeric(max_attempts) || length(max_attempts) != 1L ||
      !is.finite(max_attempts) || max_attempts < 1 ||
      max_attempts != floor(max_attempts)) {
    stop("'max_attempts' must be a single finite positive integer (>= 1).", call. = FALSE)
  }
  max_attempts <- as.integer(max_attempts)

  if (!is.numeric(backoff_base) || length(backoff_base) != 1L ||
      !is.finite(backoff_base) || backoff_base < 0) {
    stop("'backoff_base' must be a single finite non-negative number (>= 0).", call. = FALSE)
  }

  download_with_utils <- function() {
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

  last_err <- NULL
  for (attempt in seq_len(max_attempts)) {
    ok <- tryCatch(
      {
        if (isTRUE(use_curl_pkg)) {
          h <- curl::new_handle(
            followlocation = TRUE,
            connecttimeout = as.integer(connect_timeout),
            low_speed_limit = as.integer(low_speed_limit),
            low_speed_time = as.integer(low_speed_time)
          )
          curl::curl_download(url = url, destfile = destfile, handle = h)
        } else {
          download_with_utils()
        }
        TRUE
      },
      error = function(e) {
        last_err <<- conditionMessage(e)
        unlink(destfile, force = TRUE)
        FALSE
      }
    )

    if (isTRUE(ok)) {
      return(invisible(destfile))
    }

    if (attempt < max_attempts) {
      delay <- backoff_base * (2^(attempt - 1L))
      message(
        sprintf(
          "Download attempt %d/%d failed (%s); retrying in %gs...",
          attempt,
          max_attempts,
          last_err,
          delay
        )
      )
      sleep_fn(delay)
    }
  }

  stop(
    sprintf(
      paste0(
        "Download failed after %d attempt(s) for '%s': %s. ",
        "Check your Wi-Fi/network connection and re-run setup."
      ),
      max_attempts,
      url,
      last_err
    ),
    call. = FALSE
  )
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
        paste0(
          "Conda installation prefix cannot contain whitespace: '%s'. ",
          "Please supply a path without spaces (for example on macOS: ",
          "conda_whats_installed(prefix = \"/Users/Shared/biol4315-conda\"))."
        ),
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
