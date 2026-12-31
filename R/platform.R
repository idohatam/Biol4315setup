#' Assert That the Host Operating System Is Supported
#'
#' Guards against native Windows R sessions, where Bioconda bioinformatics
#' tools (`hisat2`, `samtools`, `bowtie2`, `bwa`) are not distributed for
#' `win-64`. Emits a student-friendly WSL2 Ubuntu setup error via `stop()`
#' before any network, filesystem, or subprocess action occurs.
#'
#' @param sysname Character scalar giving the operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#' @param os_type Optional character scalar giving `.Platform$OS.type`. Defaults
#'   to `.Platform$OS.type` only when `sysname` is omitted so mocked Linux/macOS
#'   calls running on Windows CI do not falsely trigger the guard.
#'
#' @return Invisibly returns `TRUE` on non-Windows hosts.
#'
#' @keywords internal
#' @noRd
assert_supported_os <- function(sysname = Sys.info()[["sysname"]],
                                os_type = if (missing(sysname)) .Platform$OS.type else NULL) {
  if (identical(sysname, "Windows") || identical(os_type, "windows")) {
    stop(
      paste(
        "Biol4315setup cannot run in native Windows R because Bioconda bioinformatics",
        "tools (hisat2, samtools, bowtie2, bwa) are not distributed for win-64.",
        "",
        "To set up BIOL 4315 on Windows, use WSL2 (Ubuntu):",
        "  1. Open PowerShell as Administrator and run:",
        "       wsl --install -d Ubuntu-24.04",
        "  2. Reboot if prompted, open the Ubuntu terminal, and create your Linux user.",
        "  3. Install R (4.6+) and system libraries inside Ubuntu (see README.md).",
        "  4. Start R inside WSL2 Ubuntu (or connect Positron/RStudio Server to WSL2)",
        "     and re-run: Biol4315setup::conda_whats_installed()",
        sep = "\n"
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Detect Windows Subsystem for Linux (WSL) Environment Metadata
#'
#' Inspects `WSL_DISTRO_NAME`, `WSL_INTEROP`, and `/proc/version` on Linux hosts
#' to report whether R is running inside WSL, whether it is WSL2 or WSL1, and
#' the Linux distribution name. Used for diagnostics only; core Linux setup
#' behavior remains identical.
#'
#' @param sysname Character scalar giving the operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#' @param env Named character vector or list of environment variables
#'   (default: `Sys.getenv()`).
#' @param proc_version_path Character scalar path to `/proc/version`.
#'
#' @return A named list with elements `is_wsl` (logical scalar), `wsl_version`
#'   (`"2"`, `"1"`, or `NA_character_`), and `distro` (character scalar or
#'   `NA_character_`).
#'
#' @keywords internal
#' @noRd
detect_wsl <- function(sysname = Sys.info()[["sysname"]],
                       env = Sys.getenv(),
                       proc_version_path = "/proc/version") {
  if (!identical(sysname, "Linux")) {
    return(list(
      is_wsl = FALSE,
      wsl_version = NA_character_,
      distro = NA_character_
    ))
  }

  get_env_val <- function(key) {
    if (is.null(env) || length(env) == 0L) {
      return("")
    }
    if (is.list(env)) {
      val <- env[[key]]
    } else {
      nms <- names(env)
      if (is.null(nms) || !(key %in% nms)) {
        return("")
      }
      val <- unname(env[[key]])
    }
    if (is.null(val) || length(val) == 0L || is.na(val[1L])) {
      return("")
    }
    trimws(as.character(val[1L]))
  }

  distro_val <- get_env_val("WSL_DISTRO_NAME")
  interop_val <- get_env_val("WSL_INTEROP")

  proc_version_text <- ""
  if (is.character(proc_version_path) && length(proc_version_path) == 1L &&
      !is.na(proc_version_path) && nzchar(proc_version_path) &&
      file.exists(proc_version_path)) {
    proc_version_text <- tryCatch(
      paste(readLines(proc_version_path, warn = FALSE), collapse = " "),
      error = function(e) ""
    )
  }

  has_distro <- nzchar(distro_val)
  has_interop <- nzchar(interop_val)
  has_microsoft <- nzchar(proc_version_text) &&
    grepl("microsoft", proc_version_text, ignore.case = TRUE)

  if (!has_distro && !has_interop && !has_microsoft) {
    return(list(
      is_wsl = FALSE,
      wsl_version = NA_character_,
      distro = NA_character_
    ))
  }

  is_wsl2 <- has_interop ||
    (nzchar(proc_version_text) &&
      grepl("wsl2|microsoft-standard", proc_version_text, ignore.case = TRUE))

  list(
    is_wsl = TRUE,
    wsl_version = if (is_wsl2) "2" else "1",
    distro = if (has_distro) distro_val else NA_character_
  )
}

#' Warn When a Conda Prefix Points to a Windows NTFS Mount Under WSL
#'
#' Checks the expanded path, normalized path, and any symlink targets along the
#' prefix path. Emits a non-blocking warning under WSL if the target resides on
#' `/mnt/<drive>/...` (Windows NTFS DrvFs).
#'
#' @param prefix Character scalar target Conda prefix path.
#' @param wsl_info WSL metadata list returned by `detect_wsl()`.
#'
#' @return Invisibly returns `TRUE` if a warning was emitted, `FALSE` otherwise.
#'
#' @keywords internal
#' @noRd
warn_if_wsl_mnt_prefix <- function(prefix, wsl_info) {
  if (!is.list(wsl_info) || !isTRUE(wsl_info$is_wsl)) {
    return(invisible(FALSE))
  }
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix)) {
    return(invisible(FALSE))
  }

  expanded <- path.expand(prefix)
  normalized <- normalizePath(expanded, mustWork = FALSE)
  candidates <- c(expanded, normalized)

  cur <- expanded
  for (i in seq_len(32L)) {
    lt <- tryCatch(unname(Sys.readlink(cur)), error = function(e) "")
    if (is.character(lt) && length(lt) == 1L && !is.na(lt) && nzchar(lt)) {
      if (!startsWith(lt, "/")) {
        lt <- file.path(dirname(cur), lt)
      }
      candidates <- c(candidates, lt, normalizePath(lt, mustWork = FALSE))
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) {
      break
    }
    cur <- parent
  }

  if (any(grepl("^/mnt/[A-Za-z](/|$)", candidates))) {
    warning(
      sprintf(
        paste0(
          "Conda prefix '%s' targets a Windows NTFS mount (/mnt/...). ",
          "Under WSL2, Windows NTFS is 10-50x slower than Linux ext4 and breaks ",
          "Conda POSIX symlinks and permissions. ",
          "Recommended: install Conda on Linux ext4 (for example, '~/miniforge3')."
        ),
        prefix
      ),
      call. = FALSE
    )
    return(invisible(TRUE))
  }

  invisible(FALSE)
}

#' Resolve Platform Metadata for Conda and Environment Setup
#'
#' Maps operating system (`sysname`) and CPU architecture (`machine`) values
#' from `Sys.info()` to Conda subdir, Miniforge3 installer URL, `PATH` ordering,
#' default shell, and WSL diagnostic metadata. Stops immediately with WSL2
#' guidance on native Windows.
#'
#' @param sysname Character scalar giving the operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#' @param machine Character scalar giving the CPU architecture
#'   (default: `Sys.info()[["machine"]]`).
#' @param env Named character vector or list of environment variables forwarded
#'   to `detect_wsl()` (default: `Sys.getenv()`).
#' @param proc_version_path Character scalar path to `/proc/version` forwarded
#'   to `detect_wsl()`.
#'
#' @return A named list with elements `sysname`, `machine`, `os`, `subdir`,
#'   `installer_url`, `path_order`, `default_shell`, and `wsl`.
#'
#' @keywords internal
#' @noRd
resolve_platform <- function(sysname = Sys.info()[["sysname"]],
                             machine = Sys.info()[["machine"]],
                             env = Sys.getenv(),
                             proc_version_path = "/proc/version") {
  os_type <- if (missing(sysname)) .Platform$OS.type else NULL
  assert_supported_os(sysname = sysname, os_type = os_type)

  if (!is.character(sysname) || length(sysname) != 1L || is.na(sysname) || !nzchar(sysname)) {
    stop("Could not determine operating system ('sysname' is missing or empty).", call. = FALSE)
  }
  if (!is.character(machine) || length(machine) != 1L || is.na(machine) || !nzchar(machine)) {
    stop("Could not determine CPU architecture ('machine' is missing or empty).", call. = FALSE)
  }

  platform_table <- list(
    Darwin = list(
      arm64 = list(
        sysname = "Darwin",
        machine = "arm64",
        os = "macos",
        subdir = "osx-arm64",
        installer_url = "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-MacOSX-arm64.sh",
        path_order = "prepend",
        default_shell = "zsh"
      ),
      x86_64 = list(
        sysname = "Darwin",
        machine = "x86_64",
        os = "macos",
        subdir = "osx-x86_64",
        installer_url = "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-MacOSX-x86_64.sh",
        path_order = "prepend",
        default_shell = "zsh"
      )
    ),
    Linux = list(
      x86_64 = list(
        sysname = "Linux",
        machine = "x86_64",
        os = "linux",
        subdir = "linux-64",
        installer_url = "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-x86_64.sh",
        path_order = "append",
        default_shell = "bash"
      ),
      aarch64 = list(
        sysname = "Linux",
        machine = "aarch64",
        os = "linux",
        subdir = "linux-aarch64",
        installer_url = "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-aarch64.sh",
        path_order = "append",
        default_shell = "bash"
      ),
      arm64 = list(
        sysname = "Linux",
        machine = "arm64",
        os = "linux",
        subdir = "linux-aarch64",
        installer_url = "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-aarch64.sh",
        path_order = "append",
        default_shell = "bash"
      )
    )
  )

  os_entries <- platform_table[[sysname]]
  if (is.null(os_entries)) {
    stop(
      sprintf(
        paste0(
          "Unsupported platform: sysname = '%s', machine = '%s'. ",
          "Supported targets: macOS (Darwin/arm64 [osx-arm64], Darwin/x86_64 [osx-x86_64]) ",
          "and Linux (Linux/x86_64 [linux-64], Linux/aarch64 or Linux/arm64 [linux-aarch64])."
        ),
        sysname,
        machine
      ),
      call. = FALSE
    )
  }

  spec <- os_entries[[machine]]
  if (is.null(spec)) {
    stop(
      sprintf(
        "Unsupported architecture for '%s': machine = '%s'. Supported architectures: %s.",
        sysname,
        machine,
        paste(names(os_entries), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  spec$wsl <- detect_wsl(
    sysname = sysname,
    env = env,
    proc_version_path = proc_version_path
  )

  spec
}

#' Log Detected Platform Information at Startup
#'
#' Emits a startup diagnostic message showing detected `sysname`, `machine`, and
#' Conda subdir to aid troubleshooting (such as x86_64 R running under Rosetta
#' on Apple Silicon or WSL2/WSL1 on Windows).
#'
#' @param platform A platform metadata list returned by `resolve_platform()`.
#' @param wsl_info Optional WSL metadata list (default: `platform$wsl`).
#' @param show_progress Logical scalar controlling informational `message()`
#'   output (default: `TRUE`). Warnings are always emitted.
#'
#' @return Invisibly returns `platform`.
#'
#' @keywords internal
#' @noRd
log_platform_info <- function(platform, wsl_info = platform$wsl, show_progress = TRUE) {
  emit_progress_notice(
    sprintf(
      "Detected platform: sysname = %s, machine = %s (Conda subdir: %s)",
      platform$sysname,
      platform$machine,
      platform$subdir
    ),
    show_progress = show_progress
  )
  if (identical(platform$sysname, "Darwin") && identical(platform$machine, "x86_64")) {
    emit_progress_notice(
      paste0(
        "Note: R is running as x86_64 on macOS. If you are on Apple Silicon, ",
        "this indicates an Intel/Rosetta R build; osx-x86_64 tools will be installed."
      ),
      show_progress = show_progress
    )
  }
  if (is.list(wsl_info) && isTRUE(wsl_info$is_wsl)) {
    distro_label <- if (!is.null(wsl_info$distro) && !is.na(wsl_info$distro) && nzchar(wsl_info$distro)) {
      wsl_info$distro
    } else {
      "unknown distro"
    }
    ver_label <- if (!is.null(wsl_info$wsl_version) && !is.na(wsl_info$wsl_version) && nzchar(wsl_info$wsl_version)) {
      paste0("WSL", wsl_info$wsl_version)
    } else {
      "WSL"
    }
    emit_progress_notice(
      sprintf("Detected %s (%s); running Linux setup workflow.", ver_label, distro_label),
      show_progress = show_progress
    )
    if (identical(wsl_info$wsl_version, "1")) {
      distro_arg <- if (!is.null(wsl_info$distro) && !is.na(wsl_info$distro) && nzchar(wsl_info$distro)) {
        wsl_info$distro
      } else {
        "<distro>"
      }
      warning(
        sprintf(
          paste0(
            "WSL1 detected (%s). WSL1 has limited Linux syscall compatibility and slower I/O. ",
            "Please upgrade to WSL2 from PowerShell: wsl --set-version %s 2"
          ),
          distro_label,
          distro_arg
        ),
        call. = FALSE
      )
    }
  }
  invisible(platform)
}
