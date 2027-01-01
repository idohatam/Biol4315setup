#' Return the Required Course CLI Tools Installed via Conda
#'
#' @return Character vector of Conda package names required for BIOL 4315.
#'
#' @keywords internal
#' @noRd
course_conda_tools <- function() {
  c("hisat2", "samtools", "bowtie2", "bwa", "wget")
}

#' Write Deterministic Environment-Local `.condarc`
#'
#' Writes channel configuration (`conda-forge`, `bioconda`, and
#' `channel_priority: strict`) inside `<env_path>/.condarc` without touching
#' `~/.condarc` or the base Conda environment.
#'
#' @param env_path Character scalar path to the target Conda environment.
#'
#' @return Character scalar path to the written `.condarc` file.
#'
#' @keywords internal
#' @noRd
write_env_condarc <- function(env_path) {
  if (!dir.exists(env_path)) {
    dir.create(env_path, recursive = TRUE, showWarnings = FALSE)
  }
  condarc_path <- file.path(env_path, ".condarc")
  lines <- c(
    "channels:",
    "  - conda-forge",
    "  - bioconda",
    "channel_priority: strict"
  )
  writeLines(lines, con = condarc_path, sep = "\n", useBytes = TRUE)
  condarc_path
}

#' Parse Exact Package Names from `conda list` Output
#'
#' Strips empty lines and `#` comment lines, then extracts the exact first
#' whitespace-delimited token (column 1) from each package row.
#'
#' @param output Character vector of lines produced by `conda list -p <env>`.
#'
#' @return Character vector of unique installed package names.
#'
#' @keywords internal
#' @noRd
parse_conda_list_packages <- function(output) {
  if (length(output) == 0L) {
    return(character())
  }
  lines <- trimws(as.character(output))
  lines <- lines[nzchar(lines) & !grepl("^#", lines)]
  if (length(lines) == 0L) {
    return(character())
  }
  pkgs <- sub("[[:space:]].*$", "", lines)
  unique(pkgs[nzchar(pkgs)])
}

#' Create or Update the Dedicated BIOL 4315 Conda Environment
#'
#' Targets `<prefix>/envs/<env_name>` explicitly via `-p` (never `-n`), uses a
#' single batched solve with `--override-channels -c conda-forge -c bioconda`,
#' writes an environment-local `.condarc`, and verifies that all required tool
#' executables exist under `<env_path>/bin`.
#'
#' @param conda_info List containing `prefix`, `conda_bin`, and optionally
#'   `mamba_bin`.
#' @param env_name Character scalar name of the dedicated Conda environment
#'   (default: `"biol4315"`).
#' @param tools Character vector of required Conda packages (default:
#'   `course_conda_tools()`).
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#' @param dir_exists_fn Function used to check directory existence (default:
#'   `dir.exists`).
#' @param is_executable_fn Function used to check executable permissions
#'   (default: `is_executable_file()`).
#' @param show_progress Logical scalar controlling progress `message()` notices
#'   (default: `TRUE`).
#'
#' @return A structured step result list with elements `ok`, `status`,
#'   `env_name`, `env_path`, `env_bin`, `condarc`, `installed`,
#'   `already_installed`, `tool_paths`, and `message`.
#'
#' @keywords internal
#' @noRd
setup_conda_env <- function(conda_info,
                            env_name = "biol4315",
                            tools = course_conda_tools(),
                            runner = NULL,
                            dir_exists_fn = dir.exists,
                            is_executable_fn = is_executable_file,
                            show_progress = TRUE) {
  if (!is.character(env_name) || length(env_name) != 1L || is.na(env_name) ||
      !nzchar(env_name) || grepl("[[:space:]/\\\\]", env_name)) {
    stop(
      sprintf("'env_name' must be a single non-empty name without whitespace or path separators: '%s'.", as.character(env_name)[1L]),
      call. = FALSE
    )
  }

  prefix <- path.expand(conda_info$prefix)
  if (nchar(prefix) > 1L) {
    prefix <- sub("/+$", "", prefix)
  }

  env_path <- file.path(prefix, "envs", env_name)
  env_bin <- file.path(env_path, "bin")
  conda_bin <- resolve_conda_bin(conda_info)
  solver_bin <- resolve_conda_solver(conda_info, is_executable_fn = is_executable_fn)
  env_vars <- conda_subprocess_env(prefix)

  env_exists <- isTRUE(dir_exists_fn(file.path(env_path, "conda-meta")))
  installed <- character()
  already_installed <- character()
  n_total_tools <- length(tools)

  if (!env_exists) {
    t_env <- proc.time()[["elapsed"]]
    emit_progress_notice(
      sprintf(
        "Creating Conda environment '%s' at '%s' with %d/%d Bioconda CLI tools (%s); this may take a few minutes...",
        env_name,
        env_path,
        n_total_tools,
        n_total_tools,
        paste(tools, collapse = ", ")
      ),
      show_progress = show_progress
    )
    res <- run_cmd(
      command = solver_bin,
      args = c(
        "create", "-y", "-p", env_path,
        "--override-channels", "-c", "conda-forge", "-c", "bioconda",
        tools
      ),
      env = env_vars,
      runner = runner
    )
    if (!isTRUE(res$ok)) {
      stop(
        sprintf(
          "Failed to create Conda environment '%s' at '%s' (exit status %d).\nCaptured output tail:\n%s",
          env_name,
          env_path,
          res$status,
          format_cmd_output_tail(res$output)
        ),
        call. = FALSE
      )
    }
    condarc_path <- write_env_condarc(env_path)
    installed <- tools
    status <- "created"
    emit_progress_notice(
      sprintf(
        "Created Conda environment '%s' (%d/%d Bioconda CLI tools ready; done in %s).",
        env_name,
        n_total_tools,
        n_total_tools,
        format_elapsed(proc.time()[["elapsed"]] - t_env)
      ),
      show_progress = show_progress
    )
  } else {
    list_res <- run_cmd(
      command = conda_bin,
      args = c("list", "-p", env_path),
      env = env_vars,
      runner = runner
    )
    if (!isTRUE(list_res$ok)) {
      stop(
        sprintf(
          paste0(
            "Failed to list packages in Conda environment '%s' (exit status %d). ",
            "The environment may be corrupted or partially created. ",
            "Remove it and re-run setup:\n  rm -rf %s\n",
            "Then run Biol4315setup::conda_whats_installed() again.\n",
            "Captured output tail:\n%s"
          ),
          env_path,
          list_res$status,
          shQuote(env_path, type = "sh"),
          format_cmd_output_tail(list_res$output)
        ),
        call. = FALSE
      )
    }

    installed_pkgs <- parse_conda_list_packages(list_res$output)
    listed_tools <- tools[tools %in% installed_pkgs]
    missing_from_list <- setdiff(tools, installed_pkgs)
    missing_bins_on_disk <- tools[!vapply(file.path(env_bin, tools), is_executable_fn, logical(1L))]
    broken_bins <- intersect(listed_tools, missing_bins_on_disk)
    repair_tools <- tools[tools %in% union(missing_from_list, missing_bins_on_disk)]
    already_installed <- setdiff(listed_tools, broken_bins)
    condarc_path <- write_env_condarc(env_path)

    if (length(missing_bins_on_disk) > 0L) {
      warning(
        sprintf(
          paste0(
            "Detected partial or interrupted Conda environment '%s' at '%s': ",
            "required tool binary(ies) missing or not executable on disk (%s). ",
            "Attempting automatic repair install for: %s."
          ),
          env_name,
          env_path,
          paste(missing_bins_on_disk, collapse = ", "),
          paste(repair_tools, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    if (length(repair_tools) > 0L) {
      t_inst <- proc.time()[["elapsed"]]
      emit_progress_notice(
        sprintf(
          "Installing %d/%d missing Bioconda CLI tool(s) into '%s' (%s); this may take a few minutes...",
          length(repair_tools),
          n_total_tools,
          env_path,
          paste(repair_tools, collapse = ", ")
        ),
        show_progress = show_progress
      )
      install_args <- c(
        "install", "-y", "-p", env_path,
        "--override-channels", "-c", "conda-forge", "-c", "bioconda",
        if (length(broken_bins) > 0L) "--force-reinstall",
        repair_tools
      )
      res <- run_cmd(
        command = solver_bin,
        args = install_args,
        env = env_vars,
        runner = runner
      )
      if (!isTRUE(res$ok)) {
        stop(
          sprintf(
            paste0(
              "Failed to install tool(s) [%s] into '%s' (exit status %d). ",
              "If the environment is corrupted, remove it and re-run setup:\n  rm -rf %s\n",
              "Captured output tail:\n%s"
            ),
            paste(repair_tools, collapse = ", "),
            env_path,
            res$status,
            shQuote(env_path, type = "sh"),
            format_cmd_output_tail(res$output)
          ),
          call. = FALSE
        )
      }
      installed <- repair_tools
      status <- "updated"
      emit_progress_notice(
        sprintf(
          "Installed %d missing Bioconda CLI tool(s) (%d/%d tools ready; done in %s).",
          length(repair_tools),
          n_total_tools,
          n_total_tools,
          format_elapsed(proc.time()[["elapsed"]] - t_inst)
        ),
        show_progress = show_progress
      )
    } else {
      emit_progress_notice(
        sprintf(
          "%d/%d Bioconda CLI tools already installed in '%s'.",
          n_total_tools,
          n_total_tools,
          env_path
        ),
        show_progress = show_progress
      )
      status <- "already_installed"
    }
  }

  tool_paths <- stats::setNames(file.path(env_bin, tools), tools)
  missing_bins <- tools[!vapply(tool_paths, is_executable_fn, logical(1L))]
  if (length(missing_bins) > 0L) {
    stop(
      sprintf(
        paste0(
          "Required tool executable(s) missing or not executable in '%s': %s. ",
          "To reset the environment and start fresh, run:\n  rm -rf %s\n",
          "Then run Biol4315setup::conda_whats_installed() again."
        ),
        env_bin,
        paste(missing_bins, collapse = ", "),
        shQuote(env_path, type = "sh")
      ),
      call. = FALSE
    )
  }

  list(
    ok = TRUE,
    status = status,
    env_name = env_name,
    env_path = env_path,
    env_bin = env_bin,
    condarc = condarc_path,
    installed = installed,
    already_installed = already_installed,
    tool_paths = tool_paths,
    message = sprintf("Conda environment '%s' is ready (%s).", env_name, status)
  )
}
