#' Run an External Command with Structured Exit-Code Handling
#'
#' Centralized wrapper around `system2()` that captures combined stdout and
#' stderr, preserves integer exit status rigorously, and supports dependency
#' injection via `runner` for unit tests.
#'
#' @param command Character scalar giving the executable to invoke.
#' @param args Character vector of command-line arguments.
#' @param env Character vector of `"KEY=VALUE"` environment overrides passed to
#'   `system2()`.
#' @param runner Optional function with signature
#'   `function(command, args, env)` returning a structured command result list.
#'
#' @return A list with elements `ok` (logical), `status` (integer), `output`
#'   (character vector), `command` (character scalar), and `args` (character
#'   vector).
#'
#' @keywords internal
#' @noRd
run_cmd <- function(command, args = character(), env = character(), runner = NULL) {
  args <- as.character(args)
  env <- as.character(env)

  if (!is.null(runner)) {
    res <- runner(command = command, args = args, env = env)
    status <- as.integer(if (is.null(res$status)) if (isTRUE(res$ok)) 0L else 1L else res$status)
    return(list(
      ok = identical(status, 0L),
      status = status,
      output = as.character(if (is.null(res$output)) character() else res$output),
      command = command,
      args = args
    ))
  }

  out <- tryCatch(
    suppressWarnings(
      system2(
        command = command,
        args = args,
        stdout = TRUE,
        stderr = TRUE,
        env = env
      )
    ),
    error = function(e) {
      msg <- conditionMessage(e)
      structure(msg, status = 127L)
    }
  )

  status <- attr(out, "status")
  if (is.null(status)) {
    status <- 0L
  }
  status <- as.integer(status)

  list(
    ok = identical(status, 0L),
    status = status,
    output = as.character(out),
    command = command,
    args = args
  )
}

#' Build Isolated Environment Variables for Conda/Mamba Subprocesses
#'
#' Produces `"KEY=VALUE"` overrides that pin Conda/Mamba root resolution and
#' channel priority to the target prefix, preventing isolated prefixes from
#' leaking into host Conda installations or `~/.condarc`.
#'
#' @param prefix Character scalar giving the Conda root prefix path.
#'
#' @return Character vector of `"KEY=VALUE"` strings suitable for `system2(env = ...)`.
#'
#' @keywords internal
#' @noRd
conda_subprocess_env <- function(prefix) {
  prefix_expanded <- path.expand(prefix)
  if (nchar(prefix_expanded) > 1L) {
    prefix_expanded <- sub("/+$", "", prefix_expanded)
  }
  c(
    paste0("MAMBA_ROOT_PREFIX=", prefix_expanded),
    paste0("CONDA_ROOT_PREFIX=", prefix_expanded),
    "CONDA_CHANNEL_PRIORITY=strict"
  )
}

#' Format the Tail of Captured Command Output for Diagnostics
#'
#' @param output Character vector of captured stdout/stderr lines.
#' @param n Integer maximum number of trailing lines to keep.
#'
#' @return Character scalar containing up to the last `n` output lines.
#'
#' @keywords internal
#' @noRd
format_cmd_output_tail <- function(output, n = 20L) {
  output <- as.character(output)
  if (length(output) == 0L) {
    return("<no output captured>")
  }
  if (length(output) > n) {
    output <- output[seq.int(length(output) - n + 1L, length(output))]
  }
  paste(output, collapse = "\n")
}
