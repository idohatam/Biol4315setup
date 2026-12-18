#' Set Up the BIOL 4315 Conda and R Computational Environment
#'
#' Orchestrates the end-to-end setup workflow for BIOL 4315: detects the host
#' platform and architecture, detects an existing Conda installation or installs
#' Miniforge3, creates or updates the dedicated Conda environment with required
#' command-line bioinformatics tools (`hisat2`, `samtools`, `bowtie2`, `bwa`,
#' `wget`), configures persistent `.Renviron` and live session `PATH` entries,
#' optionally initializes interactive shell Conda integration, and installs
#' required CRAN, Bioconductor, and GitHub R packages.
#'
#' @param prefix Optional character scalar giving an explicit Conda installation
#'   prefix (for example, `"/tmp/my-conda"`). When non-`NULL`, only that prefix
#'   is inspected or created, with no fallback to home-directory Conda installs
#'   or `PATH`. When `NULL` (default), probes `~/miniforge3`, `~/miniconda3`,
#'   `~/mambaforge`, and `PATH`, defaulting to `~/miniforge3` if none is found.
#' @param env_name Character scalar naming the dedicated Conda environment
#'   created under `<prefix>/envs/<env_name>` (default: `"biol4315"`).
#' @param renviron_path Optional character scalar overriding the target
#'   `.Renviron` file path. When `NULL` (default), uses `R_ENVIRON_USER` if set
#'   or `~/.Renviron`.
#' @param update_shell_rc Logical scalar indicating whether to run
#'   `<prefix>/bin/conda init <shell>` to configure interactive terminal shells
#'   (default: `TRUE`). Set to `FALSE` to leave shell rc files untouched.
#'
#' @return A named list summarizing the workflow with elements:
#' \describe{
#'   \item{`ok`}{Logical scalar indicating whether every stage succeeded.}
#'   \item{`platform`}{Platform metadata list (`sysname`, `machine`, `os`,
#'     `subdir`, `installer_url`, `path_order`, `default_shell`, and `wsl`,
#'     where `wsl` contains `is_wsl`, `wsl_version`, and `distro`).}
#'   \item{`conda`}{Conda detection or Miniforge3 installation step result.}
#'   \item{`env`}{Dedicated Conda environment and CLI tool setup step result.}
#'   \item{`path`}{Persistent `.Renviron`, live session `PATH`, and
#'     `Sys.which()` verification result.}
#'   \item{`shell_init`}{Interactive shell `conda init` step result (or skipped
#'     status).}
#'   \item{`r_packages`}{CRAN, Bioconductor, and GitHub R package installation
#'     result.}
#' }
#'
#' @details
#' Supports macOS on Apple Silicon (`osx-arm64`) and Intel (`osx-x86_64`),
#' Linux (`linux-64`, `linux-aarch64`), and Windows via WSL2 Ubuntu
#' (`sysname == "Linux"`). Native Windows R sessions
#' (`Sys.info()[["sysname"]] == "Windows"`) fail fast with an informative error
#' directing users to WSL2 Ubuntu because Bioconda does not distribute `win-64`
#' binaries.
#'
#' The `.Renviron` `PATH` update uses an idempotent managed marker block and an
#' OS-aware ordering policy: `<env_bin>` and `<prefix>/condabin` are prepended
#' on macOS and appended on Linux/WSL2 so Conda toolchains do not shadow system
#' libraries during Linux R source compilation. `LD_LIBRARY_PATH` is never set.
#'
#' On supported Ubuntu releases (`resolute` and `noble` on `x86_64` and
#' `aarch64`; `jammy` on `x86_64`), the R package installer runs a 5-second
#' HTTP HEAD probe against Posit Package Manager (`p3m.dev`) to enable binary
#' CRAN and `BioC_mirror` repositories when no custom mirror is configured,
#' falling back to `https://cloud.r-project.org` if unavailable. All modified
#' R `options()` are restored on exit.
#'
#' Under WSL, non-blocking warnings are emitted if WSL1 is detected or if the
#' target Conda `prefix` points to a Windows NTFS mount (`/mnt/*`). Critical
#' failures during OS verification, platform resolution, Miniforge3
#' installation, or Conda environment creation raise errors via `stop()`.
#' Partial R package, `PATH`, or shell initialization issues emit warnings and
#' set `ok = FALSE` in the returned summary list.
#'
#' @examples
#' \dontrun{
#'   # Run the full setup workflow with default user paths
#'   report <- conda_whats_installed()
#'   report$ok
#'
#'   # Run in an isolated prefix without modifying shell rc files
#'   report <- conda_whats_installed(
#'     prefix = "/tmp/biol4315-conda",
#'     renviron_path = "/tmp/biol4315.Renviron",
#'     update_shell_rc = FALSE
#'   )
#' }
#'
#' @export
conda_whats_installed <- function(prefix = NULL,
                                  env_name = "biol4315",
                                  renviron_path = NULL,
                                  update_shell_rc = TRUE) {
  assert_supported_os()
  platform <- resolve_platform()
  log_platform_info(platform)

  conda_info <- find_conda_prefix(prefix = prefix)
  warn_if_wsl_mnt_prefix(prefix = conda_info$prefix, wsl_info = platform$wsl)
  if (isTRUE(conda_info$found)) {
    message(
      sprintf(
        "Existing Conda installation found at '%s' (source: %s).",
        conda_info$prefix,
        conda_info$source
      )
    )
    conda_res <- list(
      ok = TRUE,
      status = "reused",
      prefix = conda_info$prefix,
      conda_bin = conda_info$conda_bin,
      mamba_bin = conda_info$mamba_bin,
      installed = FALSE,
      reused = TRUE,
      source = conda_info$source,
      message = sprintf("Reusing existing Conda installation at '%s'.", conda_info$prefix)
    )
  } else {
    message(
      sprintf(
        "No Conda installation found at target prefix '%s'; installing Miniforge3.",
        conda_info$prefix
      )
    )
    conda_res <- install_miniforge(prefix = conda_info$prefix, platform = platform)
    conda_res$source <- conda_info$source
  }

  env_res <- setup_conda_env(conda_info = conda_res, env_name = env_name)

  condabin <- file.path(conda_res$prefix, "condabin")
  path_res <- configure_env_path(
    env_bin = env_res$env_bin,
    condabin = condabin,
    renviron_path = renviron_path,
    sysname = platform$sysname
  )
  if (!isTRUE(path_res$ok)) {
    warning(path_res$message, call. = FALSE)
  }

  shell_res <- init_conda_shell(
    conda_bin = conda_res$conda_bin,
    prefix = conda_res$prefix,
    update_shell_rc = update_shell_rc,
    sysname = platform$sysname
  )
  if (!isTRUE(shell_res$ok)) {
    warning(shell_res$message, call. = FALSE)
  }

  message("Checking and installing required R packages...")
  r_pkg_res <- package_setup(
    sysname = platform$sysname,
    machine = platform$machine
  )
  if (!isTRUE(r_pkg_res$ok)) {
    warning(r_pkg_res$message, call. = FALSE)
  }

  overall_ok <- isTRUE(conda_res$ok) &&
    isTRUE(env_res$ok) &&
    isTRUE(path_res$ok) &&
    isTRUE(shell_res$ok) &&
    isTRUE(r_pkg_res$ok)

  if (overall_ok) {
    message("BIOL 4315 setup workflow completed successfully.")
  } else {
    message("BIOL 4315 setup workflow finished with warnings; inspect the returned report.")
  }

  list(
    ok = overall_ok,
    platform = platform,
    conda = conda_res,
    env = env_res,
    path = path_res,
    shell_init = shell_res,
    r_packages = r_pkg_res
  )
}
