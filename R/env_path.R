#' Resolve Target `.Renviron` File Path
#'
#' Uses `renviron_path` when supplied, otherwise `R_ENVIRON_USER` if set and
#' non-empty, otherwise `~/.Renviron`.
#'
#' @param renviron_path Optional character scalar path override.
#'
#' @return Expanded character scalar path to the `.Renviron` file.
#'
#' @keywords internal
#' @noRd
resolve_renviron_path <- function(renviron_path = NULL) {
  if (!is.null(renviron_path)) {
    if (!is.character(renviron_path) || length(renviron_path) != 1L ||
        is.na(renviron_path) || !nzchar(renviron_path)) {
      stop("'renviron_path' must be NULL or a single non-empty character string.", call. = FALSE)
    }
    return(path.expand(renviron_path))
  }

  env_user <- Sys.getenv("R_ENVIRON_USER", unset = "")
  if (nzchar(env_user)) {
    return(path.expand(env_user))
  }

  path.expand("~/.Renviron")
}

#' Format the Managed `.Renviron` `PATH` Assignment Line
#'
#' Prepends `<env_bin>:<condabin>` on macOS (`Darwin`) and appends on `Linux`,
#' always providing a safe default fallback when `PATH` is unset. Never sets
#' `LD_LIBRARY_PATH`.
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param condabin Character scalar path to `<prefix>/condabin`.
#' @param sysname Character scalar operating system name (`"Darwin"` or
#'   `"Linux"`).
#'
#' @return Character scalar `PATH="..."` line for `.Renviron`.
#'
#' @keywords internal
#' @noRd
format_renviron_path_line <- function(env_bin,
                                      condabin,
                                      sysname = Sys.info()[["sysname"]]) {
  fallback <- "/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
  if (identical(sysname, "Darwin")) {
    paste0('PATH="', env_bin, ":", condabin, ':${PATH:-', fallback, '}"')
  } else if (identical(sysname, "Linux")) {
    paste0('PATH="${PATH:-', fallback, '}:', env_bin, ":", condabin, '"')
  } else {
    stop(
      sprintf("Unsupported operating system '%s' for .Renviron PATH configuration.", sysname),
      call. = FALSE
    )
  }
}

#' Update `.Renviron` with an Idempotent Managed `PATH` Block
#'
#' Preserves all unrelated lines verbatim, replaces any existing
#' `Biol4315setup` managed block in-place, handles files with or without a
#' trailing newline, and guarantees a trailing newline on write.
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param condabin Character scalar path to `<prefix>/condabin`.
#' @param renviron_path Optional character scalar path override.
#' @param sysname Character scalar operating system name.
#'
#' @return A list with elements `ok`, `renviron_path`, `updated`, and
#'   `path_line`.
#'
#' @keywords internal
#' @noRd
update_renviron_path <- function(env_bin,
                                 condabin,
                                 renviron_path = NULL,
                                 sysname = Sys.info()[["sysname"]]) {
  start_marker <- "# >>> Biol4315setup initialize >>>"
  end_marker <- "# <<< Biol4315setup initialize <<<"

  target <- resolve_renviron_path(renviron_path)
  parent_dir <- dirname(target)
  if (!dir.exists(parent_dir)) {
    dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
  }

  path_line <- format_renviron_path_line(env_bin = env_bin, condabin = condabin, sysname = sysname)
  block <- c(start_marker, path_line, end_marker)

  if (file.exists(target)) {
    existing <- readLines(target, warn = FALSE)
    start_idx <- which(trimws(existing) == start_marker)
    end_idx <- which(trimws(existing) == end_marker)

    if (length(start_idx) > 0L && length(end_idx) > 0L && start_idx[1L] <= end_idx[1L]) {
      before <- if (start_idx[1L] > 1L) existing[seq_len(start_idx[1L] - 1L)] else character()
      after <- if (end_idx[1L] < length(existing)) {
        existing[seq.int(end_idx[1L] + 1L, length(existing))]
      } else {
        character()
      }
      new_lines <- c(before, block, after)
    } else if (length(existing) > 0L) {
      new_lines <- c(existing, block)
    } else {
      new_lines <- block
    }
  } else {
    new_lines <- block
  }

  desired_text <- paste0(paste(new_lines, collapse = "\n"), "\n")
  desired_raw <- charToRaw(desired_text)

  needs_write <- TRUE
  if (file.exists(target)) {
    file_sz <- file.info(target)$size
    if (!is.na(file_sz)) {
      current_raw <- readBin(target, what = "raw", n = file_sz)
      if (identical(current_raw, desired_raw)) {
        needs_write <- FALSE
      }
    }
  }

  if (needs_write) {
    writeBin(desired_raw, con = target)
  }

  list(
    ok = TRUE,
    renviron_path = target,
    updated = needs_write,
    path_line = path_line
  )
}

#' Update Live R Session `PATH` Without Invoking a Shell
#'
#' Prepends (`Darwin`) or appends (`Linux`) `c(env_bin, condabin)` to the live
#' `PATH`, deduplicates entries preserving first occurrence, and updates `PATH`
#' via `Sys.setenv()`.
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param condabin Character scalar path to `<prefix>/condabin`.
#' @param sysname Character scalar operating system name.
#'
#' @return Character scalar containing the updated `PATH` value.
#'
#' @keywords internal
#' @noRd
update_session_path <- function(env_bin,
                                condabin,
                                sysname = Sys.info()[["sysname"]]) {
  current_path <- Sys.getenv("PATH", unset = "")
  parts <- if (nzchar(current_path)) {
    strsplit(current_path, ":", fixed = TRUE)[[1L]]
  } else {
    character()
  }
  parts <- parts[nzchar(parts)]

  add_dirs <- c(env_bin, condabin)
  add_dirs <- add_dirs[nzchar(add_dirs)]

  if (identical(sysname, "Darwin")) {
    combined <- c(add_dirs, parts)
  } else if (identical(sysname, "Linux")) {
    combined <- c(parts, add_dirs)
  } else {
    stop(
      sprintf("Unsupported operating system '%s' for session PATH update.", sysname),
      call. = FALSE
    )
  }

  deduped <- combined[!duplicated(combined)]
  new_path <- paste(deduped, collapse = ":")
  Sys.setenv(PATH = new_path)
  new_path
}

#' Verify Required Course Tools Resolve via `Sys.which()`
#'
#' Checks that every required tool resolves non-empty on `PATH`, warns if any
#' core bioinformatics binary (`hisat2`, `samtools`, `bowtie2`, `bwa`) resolves
#' outside `env_bin`, and ensures `wget` exists at `<env_bin>/wget` even when
#' `Sys.which("wget")` resolves to system `/usr/bin/wget` on Linux/WSL2.
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param tools Character vector of tool names to check.
#' @param which_fn Function used to locate executables on `PATH` (default:
#'   `Sys.which`).
#' @param file_exists_fn Function used to check file existence in `env_bin`
#'   (default: `file.exists`).
#'
#' @return A list with elements `ok`, `resolved`, `missing`, `outside_env`, and
#'   `wget_in_env`.
#'
#' @keywords internal
#' @noRd
verify_tools_on_path <- function(env_bin,
                                 tools = course_conda_tools(),
                                 which_fn = Sys.which,
                                 file_exists_fn = file.exists) {
  resolved <- vapply(tools, function(tool) unname(which_fn(tool)), character(1L))
  missing <- tools[!nzchar(resolved)]

  bio_tools <- intersect(c("hisat2", "samtools", "bowtie2", "bwa"), tools)
  env_bin_norm <- normalizePath(env_bin, mustWork = FALSE)
  outside_env <- character()

  is_in_env_bin <- function(found_path) {
    found_dir <- dirname(found_path)
    found_dir_norm <- dirname(normalizePath(found_path, mustWork = FALSE))
    identical(found_dir, env_bin) || identical(found_dir_norm, env_bin_norm)
  }

  for (tool in bio_tools) {
    found_path <- resolved[[tool]]
    if (nzchar(found_path) && !is_in_env_bin(found_path)) {
      outside_env <- c(outside_env, tool)
    }
  }

  if (length(outside_env) > 0L) {
    warning(
      sprintf(
        "Bioinformatics tool(s) resolved on PATH outside '%s': %s",
        env_bin,
        paste(sprintf("%s -> %s", outside_env, resolved[outside_env]), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  wget_in_env <- TRUE
  if ("wget" %in% tools) {
    wget_resolved <- resolved[["wget"]]
    if (!nzchar(wget_resolved) || !is_in_env_bin(wget_resolved)) {
      wget_in_env <- isTRUE(file_exists_fn(file.path(env_bin, "wget")))
      if (!wget_in_env) {
        missing <- unique(c(missing, "wget"))
      }
    }
  }

  list(
    ok = length(missing) == 0L,
    resolved = resolved,
    missing = missing,
    outside_env = outside_env,
    wget_in_env = wget_in_env
  )
}

#' Configure Persistent `.Renviron` and Live Session `PATH`
#'
#' Orchestrates `.Renviron` update, live session `PATH` update, and `Sys.which()`
#' verification for all required course tools.
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param condabin Character scalar path to `<prefix>/condabin`.
#' @param renviron_path Optional character scalar path override.
#' @param sysname Character scalar operating system name.
#' @param tools Character vector of course CLI tools to verify.
#' @param which_fn Function used to locate executables on `PATH` (default:
#'   `Sys.which`).
#' @param file_exists_fn Function used to check file existence in `env_bin`
#'   (default: `file.exists`).
#' @param show_progress Logical scalar controlling progress `message()` notices
#'   (default: `TRUE`).
#'
#' @return A structured step result list.
#'
#' @keywords internal
#' @noRd
configure_env_path <- function(env_bin,
                               condabin,
                               renviron_path = NULL,
                               sysname = Sys.info()[["sysname"]],
                               tools = course_conda_tools(),
                               which_fn = Sys.which,
                               file_exists_fn = file.exists,
                               show_progress = TRUE) {
  renv_res <- update_renviron_path(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renviron_path,
    sysname = sysname
  )

  session_path <- update_session_path(
    env_bin = env_bin,
    condabin = condabin,
    sysname = sysname
  )

  verify_res <- verify_tools_on_path(
    env_bin = env_bin,
    tools = tools,
    which_fn = which_fn,
    file_exists_fn = file_exists_fn
  )

  ok <- isTRUE(renv_res$ok) && isTRUE(verify_res$ok)
  msg <- if (ok) {
    sprintf("Configured PATH in '%s' and verified all %d tools.", renv_res$renviron_path, length(tools))
  } else {
    sprintf(
      "Configured PATH in '%s', but tool(s) not found via Sys.which(): %s",
      renv_res$renviron_path,
      paste(verify_res$missing, collapse = ", ")
    )
  }

  if (ok) {
    emit_progress_notice(msg, show_progress = show_progress)
  }

  list(
    ok = ok,
    status = if (ok) "configured" else "incomplete",
    renviron_path = renv_res$renviron_path,
    renviron_updated = renv_res$updated,
    path_line = renv_res$path_line,
    session_path = session_path,
    tool_which = verify_res$resolved,
    missing_tools = verify_res$missing,
    outside_env = verify_res$outside_env,
    message = msg
  )
}

#' Conditionally Initialize Interactive Shell Conda Integration
#'
#' When `update_shell_rc` is `FALSE`, performs no subprocess calls and modifies
#' no shell rc files. When `TRUE`, runs `<prefix>/bin/conda init <shell>` (never
#' `mamba init`) for the user's detected shell (`zsh` or `bash`, defaulting to
#' `zsh` on macOS and `bash` on Linux).
#'
#' @param conda_bin Character scalar path to `<prefix>/bin/conda`.
#' @param prefix Character scalar path to the Conda root prefix.
#' @param update_shell_rc Logical scalar indicating whether to run `conda init`.
#' @param sysname Character scalar operating system name.
#' @param shell_env Character scalar shell path (default: `Sys.getenv("SHELL", "")`).
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#' @param show_progress Logical scalar controlling progress `message()` notices
#'   (default: `TRUE`).
#'
#' @return A structured step result list with elements `ok`, `status`, `shell`,
#'   and `message`.
#'
#' @keywords internal
#' @noRd
init_conda_shell <- function(conda_bin,
                             prefix,
                             update_shell_rc = TRUE,
                             sysname = Sys.info()[["sysname"]],
                             shell_env = Sys.getenv("SHELL", ""),
                             runner = NULL,
                             show_progress = TRUE) {
  if (!isTRUE(update_shell_rc)) {
    return(list(
      ok = TRUE,
      status = "skipped",
      shell = NA_character_,
      message = "Shell rc update skipped (update_shell_rc = FALSE)."
    ))
  }

  shell_base <- if (is.character(shell_env) && length(shell_env) == 1L && nzchar(shell_env)) {
    basename(shell_env)
  } else {
    ""
  }

  shell_name <- if (shell_base %in% c("zsh", "bash")) {
    shell_base
  } else if (identical(sysname, "Darwin")) {
    "zsh"
  } else {
    "bash"
  }

  t_sh <- proc.time()[["elapsed"]]
  emit_progress_notice(
    sprintf("Initializing Conda shell integration for '%s'...", shell_name),
    show_progress = show_progress
  )
  res <- run_cmd(
    command = conda_bin,
    args = c("init", shell_name),
    env = conda_subprocess_env(prefix),
    runner = runner
  )

  if (isTRUE(res$ok)) {
    emit_progress_notice(
      sprintf(
        "Initialized Conda shell integration for '%s' (done in %s).",
        shell_name,
        format_elapsed(proc.time()[["elapsed"]] - t_sh)
      ),
      show_progress = show_progress
    )
    list(
      ok = TRUE,
      status = "initialized",
      shell = shell_name,
      message = sprintf("Initialized Conda shell integration for '%s'.", shell_name)
    )
  } else {
    list(
      ok = FALSE,
      status = "failed",
      shell = shell_name,
      message = sprintf(
        "Failed to initialize Conda shell integration for '%s' (exit status %d).\nCaptured output tail:\n%s",
        shell_name,
        res$status,
        format_cmd_output_tail(res$output)
      )
    )
  }
}
