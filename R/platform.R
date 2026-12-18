#' Resolve Platform Metadata for Conda and Environment Setup
#'
#' Maps operating system (`sysname`) and CPU architecture (`machine`) values
#' from `Sys.info()` to Conda subdir, Miniforge3 installer URL, `PATH` ordering,
#' and default shell metadata.
#'
#' @param sysname Character scalar giving the operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#' @param machine Character scalar giving the CPU architecture
#'   (default: `Sys.info()[["machine"]]`).
#'
#' @return A named list with elements `sysname`, `machine`, `os`, `subdir`,
#'   `installer_url`, `path_order`, and `default_shell`.
#'
#' @keywords internal
#' @noRd
resolve_platform <- function(sysname = Sys.info()[["sysname"]],
                             machine = Sys.info()[["machine"]]) {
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
    )
  )

  os_entries <- platform_table[[sysname]]
  if (is.null(os_entries)) {
    stop(
      sprintf(
        "Unsupported platform: sysname = '%s', machine = '%s'. Currently supported macOS targets: Darwin/arm64 (osx-arm64) and Darwin/x86_64 (osx-x86_64).",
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

  spec
}

#' Log Detected Platform Information at Startup
#'
#' Emits a startup diagnostic message showing detected `sysname`, `machine`, and
#' Conda subdir to aid troubleshooting (such as x86_64 R running under Rosetta
#' on Apple Silicon).
#'
#' @param platform A platform metadata list returned by [resolve_platform()].
#'
#' @return Invisibly returns `platform`.
#'
#' @keywords internal
#' @noRd
log_platform_info <- function(platform) {
  message(
    sprintf(
      "Detected platform: sysname = %s, machine = %s (Conda subdir: %s)",
      platform$sysname,
      platform$machine,
      platform$subdir
    )
  )
  if (identical(platform$sysname, "Darwin") && identical(platform$machine, "x86_64")) {
    message(
      "Note: R is running as x86_64 on macOS. If you are on Apple Silicon, ",
      "this indicates an Intel/Rosetta R build; osx-x86_64 tools will be installed."
    )
  }
  invisible(platform)
}
