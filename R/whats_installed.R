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
#' @param ncpus Optional positive integer scalar controlling the `Ncpus`
#'   parallelism level used during CRAN and Bioconductor package installation.
#'   When `NULL` (default), preserves any pre-configured `getOption("Ncpus")`,
#'   or automatically chooses a bounded worker count
#'   `max(1L, min(cpu_cap, mem_cap, 4L))` where `cpu_cap` uses physical/cgroup
#'   CPU cores minus 1-core headroom (`max(1L, effective_cores - 1L)`),
#'   `mem_cap` uses available system/cgroup RAM reserving 2 GiB for the OS/IDE
#'   plus 2 GiB per worker (`max(1L, floor((mem_gb - 2) / 2))`), and `4L` is
#'   the global ceiling. If parallel `MAKEFLAGS` or Makevars
#'   (`R_MAKEVARS_USER` / `~/.R/Makevars`) `-j` flags (`-j > 1` or bare `-j`)
#'   are active, `Ncpus` is clamped to `1L` to prevent nested parallel
#'   compilation. Pass `1L` for unconditional sequential troubleshooting mode.
#'   Explicit values above the safe hardware limit (or when parallel
#'   `MAKEFLAGS` `-j` is active) are capped with an explanatory message.
#'   `options(Ncpus)` is restored on exit alongside all other modified R
#'   options.
#' @param show_progress Logical scalar indicating whether to emit two-tier
#'   plain-newline progress output via `message()` (default: `TRUE`): coarse
#'   `[Step 1/6]`--`[Step 6/6]` stage banners, counted missing/total package
#'   notices, upfront long-running notices, and elapsed-time summaries, with
#'   zero carriage returns (`\r`) or ANSI escape sequences. Setting `FALSE`
#'   suppresses informational progress messages without altering the returned
#'   report or suppressing warnings or errors.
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
#' CRAN and `BioC_mirror` repositories when packages are missing and no custom
#' mirror is configured, emitting a visible warning if a probe fails and
#' falling back to `https://cloud.r-project.org` or default Bioconductor source
#' builds. When all required R packages are already installed, the `p3m.dev`
#' HTTP HEAD probe is skipped entirely. CRAN and Bioconductor installations use
#' bounded `options(Ncpus = ...)` parallelism controlled by `ncpus`,
#' `compGenomRData` is installed from a pinned direct GitHub CDN archive
#' tarball via `remotes::install_url(..., upgrade = "never", build = FALSE)`
#' (avoiding unauthenticated GitHub API rate limits and supporting an optional
#' `BIOL4315_COMPGENOMRDATA_URL` override for remote mirrors or local lab
#' tarballs), and all modified R `options()` (including `Ncpus`, `timeout`,
#' `repos`, `BioC_mirror`, and `HTTPUserAgent`) are restored via `on.exit()`.
#'
#' When `show_progress = TRUE`, progress is emitted as plain-newline
#' `message()` output (`[Step 1/6]`--`[Step 6/6]` stage banners, counted
#' package notices, and elapsed-time summaries) with zero carriage returns
#' (`\r`) or ANSI escape sequences so logs stay readable in RStudio, Positron,
#' terminals, and CI.
#'
#' During `[Step 1/6]`, fast read-only preflight checks emit non-blocking
#' warnings if R is older than `4.6.0`, macOS Xcode Command Line Tools are
#' missing, Linux/WSL2 `apt` toolchain or runtime libraries are missing, R is
#' running as `root` / `sudo R`, or free disk space is below `3.0` GiB. Under
#' WSL, non-blocking warnings are also emitted if WSL1 is detected or if the
#' target Conda `prefix` points to a Windows NTFS mount (`/mnt/*`). Critical
#' failures during OS verification, platform resolution, Miniforge3
#' installation, or Conda environment creation raise errors via `stop()`.
#' Partial R package, `PATH`, or shell initialization issues emit warnings and
#' set `ok = FALSE` in the returned summary list. For a strictly read-only
#' environment diagnostic card, run [biol4315_doctor()].
#'
#' @examples
#' \dontrun{
#'   # Run the full setup workflow with default user paths
#'   report <- conda_whats_installed()
#'   report$ok
#'
#'   # Run sequentially for deterministic troubleshooting or low-RAM laptops
#'   report <- conda_whats_installed(ncpus = 1L)
#'
#'   # Silence informational progress banners while keeping warnings and errors
#'   report <- conda_whats_installed(show_progress = FALSE)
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
                                  update_shell_rc = TRUE,
                                  ncpus = NULL,
                                  show_progress = TRUE) {
  assert_supported_os()
  validate_show_progress(show_progress)
  validate_ncpus(ncpus)

  t_total <- proc.time()[["elapsed"]]

  t_step <- proc.time()[["elapsed"]]
  emit_step_banner(1L, 6L, "Checking operating system and platform...", show_progress = show_progress)
  platform <- resolve_platform()
  log_platform_info(platform, show_progress = show_progress)
  preflight_res <- run_preflight_checks(
    prefix = prefix,
    sysname = platform$sysname
  )
  for (w in preflight_res$warnings) {
    warning(w, call. = FALSE)
  }
  emit_progress_notice(
    sprintf("Platform check done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  t_step <- proc.time()[["elapsed"]]
  emit_step_banner(2L, 6L, "Checking Conda / Miniforge3 installation...", show_progress = show_progress)
  conda_info <- find_conda_prefix(prefix = prefix)
  warn_if_wsl_mnt_prefix(prefix = conda_info$prefix, wsl_info = platform$wsl)
  if (isTRUE(conda_info$found)) {
    emit_progress_notice(
      sprintf(
        "Existing Conda installation found at '%s' (source: %s).",
        conda_info$prefix,
        conda_info$source
      ),
      show_progress = show_progress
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
    emit_progress_notice(
      sprintf(
        "No Conda installation found at target prefix '%s'; installing Miniforge3.",
        conda_info$prefix
      ),
      show_progress = show_progress
    )
    conda_res <- install_miniforge(
      prefix = conda_info$prefix,
      platform = platform,
      show_progress = show_progress
    )
    conda_res$source <- conda_info$source
  }
  emit_progress_notice(
    sprintf("Conda setup done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  t_step <- proc.time()[["elapsed"]]
  emit_step_banner(
    3L,
    6L,
    sprintf("Setting up Conda environment '%s' and CLI tools...", env_name),
    show_progress = show_progress
  )
  env_res <- setup_conda_env(
    conda_info = conda_res,
    env_name = env_name,
    show_progress = show_progress
  )
  emit_progress_notice(
    sprintf("Conda environment step done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  t_step <- proc.time()[["elapsed"]]
  emit_step_banner(
    4L,
    6L,
    "Configuring R environment PATH (.Renviron) and session PATH...",
    show_progress = show_progress
  )
  condabin <- file.path(conda_res$prefix, "condabin")
  path_res <- configure_env_path(
    env_bin = env_res$env_bin,
    condabin = condabin,
    renviron_path = renviron_path,
    sysname = platform$sysname,
    show_progress = show_progress
  )
  if (!isTRUE(path_res$ok)) {
    warning(path_res$message, call. = FALSE)
  }
  emit_progress_notice(
    sprintf("PATH configuration done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  t_step <- proc.time()[["elapsed"]]
  emit_step_banner(5L, 6L, "Configuring interactive shell integration...", show_progress = show_progress)
  shell_res <- init_conda_shell(
    conda_bin = conda_res$conda_bin,
    prefix = conda_res$prefix,
    update_shell_rc = update_shell_rc,
    sysname = platform$sysname,
    show_progress = show_progress
  )
  if (!isTRUE(shell_res$ok)) {
    warning(shell_res$message, call. = FALSE)
  } else if (identical(shell_res$status, "skipped")) {
    emit_progress_notice(shell_res$message, show_progress = show_progress)
  }
  emit_progress_notice(
    sprintf("Shell integration step done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  t_step <- proc.time()[["elapsed"]]
  course_pkgs <- course_r_packages()
  n_total_r_pkgs <- length(course_pkgs$cran) + length(course_pkgs$bioconductor) + length(course_pkgs$github_pkg)
  emit_step_banner(
    6L,
    6L,
    sprintf("Checking and installing required R packages (%d course packages)...", n_total_r_pkgs),
    show_progress = show_progress
  )
  r_pkg_res <- package_setup(
    sysname = platform$sysname,
    machine = platform$machine,
    ncpus = ncpus,
    show_progress = show_progress
  )
  if (!isTRUE(r_pkg_res$ok)) {
    warning(r_pkg_res$message, call. = FALSE)
  }
  emit_progress_notice(
    sprintf("R package step done in %s.", format_elapsed(proc.time()[["elapsed"]] - t_step)),
    show_progress = show_progress
  )

  overall_ok <- isTRUE(conda_res$ok) &&
    isTRUE(env_res$ok) &&
    isTRUE(path_res$ok) &&
    isTRUE(shell_res$ok) &&
    isTRUE(r_pkg_res$ok)

  total_elapsed <- format_elapsed(proc.time()[["elapsed"]] - t_total)
  if (overall_ok) {
    emit_progress_notice(
      sprintf("BIOL 4315 setup workflow completed successfully in %s.", total_elapsed),
      show_progress = show_progress
    )
  } else {
    emit_progress_notice(
      sprintf("BIOL 4315 setup workflow finished with warnings in %s; inspect the returned report.", total_elapsed),
      show_progress = show_progress
    )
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
