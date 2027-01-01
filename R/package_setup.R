#' Return Required Course R Packages by Repository Source
#'
#' @return A named list with elements `cran`, `bioconductor`, `github_repo`,
#'   `github_pkg`, and `github_url`.
#'
#' @keywords internal
#' @noRd
course_r_packages <- function() {
  list(
    cran = c(
      "BiocManager", "vegan", "tidyverse", "knitr", "rmarkdown",
      "usethis", "fastqcr", "docopt", "DT", "pheatmap"
    ),
    bioconductor = c(
      "Rqc", "QuasR", "genomation", "GenomicRanges", "Gviz",
      "ggbio", "systemPipeR", "systemPipeRdata", "Rbowtie", "GenomicFeatures",
      "DESeq2", "edgeR", "BiocStyle", "GO.db", "dada2",
      "Biostrings", "phyloseq"
    ),
    github_repo = "compgenomr/compGenomRData",
    github_pkg = "compGenomRData",
    github_url = "https://github.com/compgenomr/compGenomRData/archive/24484cb77631e1123ead6c329b9d62c160e600c6.tar.gz"
  )
}

#' Resolve `compGenomRData` Tarball URL with Optional Environment Override
#'
#' Checks the `BIOL4315_COMPGENOMRDATA_URL` environment variable (trimmed).
#' When unset or empty/whitespace-only, returns the pinned direct GitHub CDN
#' archive tarball URL (`default_url`). When set to a remote or `file://` URL
#' (`http://`, `https://`, `ftp://`, `file://`), returns it verbatim; otherwise
#' expands `~`, normalizes path separators, and converts the local path to a
#' `file://` URL for pre-staged lab tarballs.
#'
#' @param default_url Character scalar fallback tarball URL
#'   (default: `course_r_packages()$github_url`).
#' @param env_var Character scalar environment variable name
#'   (default: `"BIOL4315_COMPGENOMRDATA_URL"`).
#'
#' @return A named list with elements `url`, `is_override`, and `raw_override`.
#'
#' @keywords internal
#' @noRd
resolve_compgenomrdata_url <- function(default_url = course_r_packages()$github_url,
                                       env_var = "BIOL4315_COMPGENOMRDATA_URL") {
  raw_val <- trimws(Sys.getenv(env_var, unset = ""))
  if (!nzchar(raw_val)) {
    return(list(
      url = default_url,
      is_override = FALSE,
      raw_override = NA_character_
    ))
  }

  if (grepl("^(https?|ftp|file)://", raw_val, ignore.case = TRUE)) {
    resolved <- raw_val
  } else {
    p <- normalizePath(path.expand(raw_val), winslash = "/", mustWork = FALSE)
    resolved <- paste0("file://", if (!startsWith(p, "/")) "/", p)
  }

  list(
    url = resolved,
    is_override = TRUE,
    raw_override = raw_val
  )
}

#' Detect Ubuntu `VERSION_CODENAME` from `/etc/os-release`
#'
#' Parses `ID` and `VERSION_CODENAME` from an `os-release` file, stripping
#' surrounding single or double quotes and whitespace. Returns `NA_character_`
#' when the file is missing/unreadable, `ID` is not `"ubuntu"`, or
#' `VERSION_CODENAME` is absent or empty.
#'
#' @param os_release_path Character scalar path to `/etc/os-release`.
#'
#' @return Lowercase Ubuntu codename scalar (e.g., `"noble"`, `"resolute"`,
#'   `"jammy"`) or `NA_character_`.
#'
#' @keywords internal
#' @noRd
detect_ubuntu_codename <- function(os_release_path = "/etc/os-release") {
  if (!is.character(os_release_path) || length(os_release_path) != 1L ||
      is.na(os_release_path) || !nzchar(os_release_path) ||
      !file.exists(os_release_path)) {
    return(NA_character_)
  }

  lines <- tryCatch(
    readLines(os_release_path, warn = FALSE),
    error = function(e) character()
  )
  if (length(lines) == 0L) {
    return(NA_character_)
  }

  parse_field <- function(key) {
    pattern <- paste0("^[[:space:]]*", key, "=")
    matches <- grep(pattern, lines, value = TRUE)
    if (length(matches) == 0L) {
      return(NA_character_)
    }
    val <- trimws(sub(pattern, "", matches[1L]))
    if (grepl('^".*"$', val) || grepl("^'.*'$", val)) {
      val <- substr(val, 2L, nchar(val) - 1L)
    }
    val <- trimws(val)
    if (!nzchar(val)) NA_character_ else val
  }

  os_id <- parse_field("ID")
  codename <- parse_field("VERSION_CODENAME")
  if (is.na(os_id) || !identical(tolower(os_id), "ubuntu") || is.na(codename)) {
    return(NA_character_)
  }

  tolower(codename)
}

#' Check Whether an Ubuntu Codename and Architecture Support `p3m.dev` Binaries
#'
#' Returns `TRUE` only for supported Ubuntu `(codename, machine)` combinations:
#' `resolute` (`x86_64`, `aarch64`, `arm64`), `noble` (`x86_64`, `aarch64`,
#' `arm64`), and `jammy` (`x86_64` only).
#'
#' @param codename Character scalar Ubuntu `VERSION_CODENAME`.
#' @param machine Character scalar CPU architecture.
#'
#' @return Logical scalar.
#'
#' @keywords internal
#' @noRd
is_p3m_supported_ubuntu <- function(codename, machine = Sys.info()[["machine"]]) {
  if (!is.character(codename) || length(codename) != 1L ||
      is.na(codename) || !nzchar(codename)) {
    return(FALSE)
  }
  if (!is.character(machine) || length(machine) != 1L ||
      is.na(machine) || !nzchar(machine)) {
    return(FALSE)
  }

  supported <- list(
    resolute = c("x86_64", "aarch64", "arm64"),
    noble = c("x86_64", "aarch64", "arm64"),
    jammy = c("x86_64")
  )
  allowed_arches <- supported[[tolower(codename)]]
  !is.null(allowed_arches) && (machine %in% allowed_arches)
}

#' Build Mandatory R `HTTPUserAgent` String for Posit Package Manager (`p3m.dev`)
#'
#' @return Character scalar User-Agent string identifying the current R build.
#'
#' @keywords internal
#' @noRd
build_p3m_user_agent <- function() {
  sprintf(
    "R/%s R (%s)",
    getRversion(),
    paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
  )
}

#' Perform a Fast 5-Second HTTP HEAD Probe
#'
#' Uses `curl::curl_fetch_memory()` with an explicit `useragent`, `nobody = TRUE`,
#' `followlocation = TRUE`, and `timeout = 5` when the `curl` package is
#' installed; otherwise falls back to vector-argument `system2("curl", ...)` if
#' the `curl` CLI is on `PATH`. Returns `FALSE` on any error or non-200 status.
#'
#' @param url Character scalar URL to probe.
#' @param user_agent Character scalar `User-Agent` header value.
#' @param timeout Numeric timeout in seconds (default: `5`).
#' @param use_curl_pkg Logical scalar indicating whether to use the `curl` R
#'   package when available (default: `requireNamespace("curl", quietly = TRUE)`).
#'
#' @return Logical scalar indicating whether the probe returned HTTP 200.
#'
#' @keywords internal
#' @noRd
probe_http_head <- function(url,
                            user_agent = build_p3m_user_agent(),
                            timeout = 5,
                            use_curl_pkg = requireNamespace("curl", quietly = TRUE)) {
  if (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url)) {
    return(FALSE)
  }

  if (isTRUE(use_curl_pkg)) {
    return(tryCatch(
      {
        h <- curl::new_handle(
          nobody = TRUE,
          followlocation = TRUE,
          timeout = timeout,
          useragent = user_agent
        )
        res <- curl::curl_fetch_memory(url, handle = h)
        identical(as.integer(res$status_code), 200L)
      },
      error = function(e) FALSE
    ))
  }

  if (nzchar(Sys.which("curl"))) {
    return(tryCatch(
      {
        status <- suppressWarnings(
          system2(
            command = "curl",
            args = c(
              "-fsSLI",
              "--max-time", shQuote(as.character(timeout)),
              "-A", shQuote(user_agent),
              shQuote(url)
            ),
            stdout = FALSE,
            stderr = FALSE
          )
        )
        identical(as.integer(status), 0L)
      },
      error = function(e) FALSE
    ))
  }

  FALSE
}

#' Check Whether `repos[["CRAN"]]` Needs a Default Mirror
#'
#' Returns `TRUE` only when `repos` is empty or `CRAN` is missing, `NA`, `""`,
#' or `"@CRAN@"`.
#'
#' @param repos Current repository vector (default: `getOption("repos")`).
#'
#' @return Logical scalar.
#'
#' @keywords internal
#' @noRd
cran_repo_needs_default <- function(repos = getOption("repos")) {
  if (is.null(repos) || length(repos) == 0L) {
    return(TRUE)
  }
  nms <- names(repos)
  if (is.null(nms)) {
    return(TRUE)
  }
  cran_idx <- match("CRAN", nms)
  if (is.na(cran_idx)) {
    return(TRUE)
  }
  cran_val <- as.character(repos[[cran_idx]])
  is.na(cran_val) || !nzchar(cran_val) || identical(cran_val, "@CRAN@")
}

#' Resolve CRAN Repository Configuration Without Overwriting Custom Mirrors
#'
#' Sets `CRAN` to `default_cran` only when missing, `NA`, empty, or `"@CRAN@"`.
#' Preserves any user-configured CRAN mirror and all other named repository
#' entries verbatim.
#'
#' @param repos Current repository vector (default: `getOption("repos")`).
#' @param default_cran Character scalar default CRAN mirror URL
#'   (default: `"https://cloud.r-project.org"`).
#'
#' @return Named character vector suitable for `options(repos = ...)`.
#'
#' @keywords internal
#' @noRd
resolve_cran_repos <- function(repos = getOption("repos"),
                               default_cran = "https://cloud.r-project.org") {
  if (is.null(repos) || length(repos) == 0L) {
    return(c(CRAN = default_cran))
  }

  nms <- names(repos)
  repos <- as.character(repos)
  if (is.null(nms)) {
    names(repos) <- rep("", length(repos))
  } else {
    names(repos) <- nms
  }

  cran_idx <- match("CRAN", names(repos))
  if (is.na(cran_idx)) {
    repos <- c(CRAN = default_cran, repos)
  } else {
    cran_val <- repos[[cran_idx]]
    if (is.na(cran_val) || !nzchar(cran_val) || identical(cran_val, "@CRAN@")) {
      repos[[cran_idx]] <- default_cran
    }
  }

  repos
}

#' Execute a Package Installation Stage While Capturing Warnings and Errors
#'
#' Runs `install_fn()` inside `withCallingHandlers()` to record all warning
#' messages without muffling/swallowing them, and catches errors via
#' `tryCatch()` (recording the error message and re-signaling a stage warning
#' as before).
#'
#' @param install_fn Zero-argument function executing the stage installer.
#' @param stage_label Character scalar used in error warning text.
#'
#' @return Named list with character vectors `warnings` and `errors`.
#'
#' @keywords internal
#' @noRd
run_pkg_install_stage <- function(install_fn, stage_label) {
  captured_warnings <- character()
  captured_errors <- character()

  tryCatch(
    withCallingHandlers(
      install_fn(),
      warning = function(w) {
        w_msg <- trimws(conditionMessage(w))
        if (nzchar(w_msg)) {
          captured_warnings <<- c(captured_warnings, w_msg)
        }
      }
    ),
    error = function(e) {
      e_msg <- trimws(conditionMessage(e))
      if (nzchar(e_msg)) {
        captured_errors <<- c(captured_errors, e_msg)
      }
      warning(sprintf("Error while installing %s: %s", stage_label, conditionMessage(e)), call. = FALSE)
    }
  )

  list(
    warnings = captured_warnings,
    errors = captured_errors
  )
}

#' Write a Compact Plain-Text Failure Summary File in `tempdir()`
#'
#' Writes failed package names and captured warning/error root causes per stage
#' to a plain-text file under `summary_dir` (default: `tempdir()`), and builds
#' a concise single-line root-cause excerpt for console diagnostics.
#'
#' @param failed_by_stage Named list (`cran`, `bioconductor`, `github`) of
#'   failed package character vectors.
#' @param stage_diagnostics Named list (`cran`, `bioconductor`, `github`), each
#'   containing `warnings` and `errors` character vectors.
#' @param summary_dir Directory in which to create the summary file
#'   (default: `tempdir()`).
#'
#' @return Named list with `path` (character scalar or `NA_character_`) and
#'   `excerpt` (character scalar).
#'
#' @keywords internal
#' @noRd
write_install_failure_summary <- function(failed_by_stage,
                                          stage_diagnostics,
                                          summary_dir = tempdir()) {
  all_failed <- c(
    failed_by_stage$cran,
    failed_by_stage$bioconductor,
    failed_by_stage$github
  )

  lines <- c(
    "=== BIOL 4315 R Package Installation Failure Summary ===",
    sprintf("Timestamp: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    sprintf("Failed packages (%d): %s", length(all_failed), paste(all_failed, collapse = ", "))
  )

  stage_titles <- c(
    cran = "CRAN",
    bioconductor = "Bioconductor",
    github = "GitHub"
  )

  root_causes <- character()

  for (st in names(stage_titles)) {
    st_failed <- failed_by_stage[[st]]
    st_diag <- stage_diagnostics[[st]]
    st_warns <- unique(if (is.list(st_diag) && !is.null(st_diag$warnings)) st_diag$warnings else character())
    st_errs <- unique(if (is.list(st_diag) && !is.null(st_diag$errors)) st_diag$errors else character())

    if (length(st_failed) == 0L && length(st_warns) == 0L && length(st_errs) == 0L) {
      next
    }

    lines <- c(
      lines,
      "",
      sprintf(
        "[%s] Failed: %s",
        stage_titles[[st]],
        if (length(st_failed) > 0L) paste(st_failed, collapse = ", ") else "(none)"
      )
    )

    if (length(st_errs) > 0L) {
      lines <- c(lines, "  Errors:")
      capped_errs <- st_errs[seq_len(min(length(st_errs), 50L))]
      lines <- c(lines, paste0("    - ", capped_errs))
      if (length(st_failed) > 0L) {
        root_causes <- c(root_causes, capped_errs)
      }
    }

    if (length(st_warns) > 0L) {
      lines <- c(lines, "  Warnings:")
      capped_warns <- st_warns[seq_len(min(length(st_warns), 50L))]
      lines <- c(lines, paste0("    - ", capped_warns))
      if (length(st_failed) > 0L) {
        root_causes <- c(root_causes, capped_warns)
      }
    }

    if (length(st_errs) == 0L && length(st_warns) == 0L) {
      lines <- c(lines, "  Captured warnings/errors: (none)")
    }
  }

  lines <- gsub("\r", "", lines, fixed = TRUE)
  lines <- gsub("\033\\[[0-9;]*[A-Za-z]", "", lines)

  summary_path <- tryCatch(
    {
      if (!dir.exists(summary_dir)) {
        dir.create(summary_dir, recursive = TRUE, showWarnings = FALSE)
      }
      out_path <- tempfile("biol4315-install-failures-", tmpdir = summary_dir, fileext = ".txt")
      writeLines(lines, con = out_path, sep = "\n", useBytes = TRUE)
      out_path
    },
    error = function(e) NA_character_
  )

  root_causes <- unique(root_causes)
  excerpt <- ""
  if (length(root_causes) > 0L) {
    top_causes <- root_causes[seq_len(min(length(root_causes), 3L))]
    top_causes <- vapply(
      top_causes,
      function(s) {
        clean <- gsub("[\r\n]+", " ", trimws(s))
        if (nchar(clean) > 200L) paste0(substr(clean, 1L, 197L), "...") else clean
      },
      character(1L)
    )
    excerpt <- paste(top_causes, collapse = "; ")
  }

  list(
    path = summary_path,
    excerpt = excerpt
  )
}

#' Install Required BIOL 4315 R Packages from CRAN, Bioconductor, and GitHub
#'
#' Checks installed packages once per stage, skips Posit Package Manager
#' (`p3m.dev`) HTTP HEAD probes when all required packages are already
#' installed, configures Ubuntu `p3m.dev` binary CRAN and `BioC_mirror`
#' repositories when reachable on supported Ubuntu releases (emitting a visible
#' warning when a probe fails and falls back to source builds), installs only
#' missing CRAN and Bioconductor packages with bounded `options(Ncpus = ...)`
#' parallelism (via `resolve_ncpus()`) and an 1800-second download timeout
#' floor, installs `compGenomRData` from a pinned direct GitHub CDN tarball URL
#' via `remotes::install_url(..., upgrade = "never", build = FALSE)` (avoiding
#' unauthenticated `api.github.com` rate limits and supporting an optional
#' `BIOL4315_COMPGENOMRDATA_URL` override for remote mirrors or local lab
#' tarballs), emits plain-newline `message()` progress notices when
#' `show_progress = TRUE`, restores all modified R `options()` (including
#' `Ncpus` and `timeout`) via `on.exit()`, and returns a structured status
#' report detailing already-installed, newly-installed, and failed packages.
#'
#' @param installed_fn Function returning a character vector of currently
#'   installed package names (default: `rownames(utils::installed.packages())`).
#' @param cran_install_fn Optional installer function for CRAN packages with
#'   signature `function(pkgs)`.
#' @param bioc_install_fn Optional installer function for Bioconductor packages
#'   with signature `function(pkgs)`.
#' @param github_install_fn Optional installer function for the GitHub tarball
#'   URL with signature `function(url)`.
#' @param sysname Character scalar operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#' @param machine Character scalar CPU architecture
#'   (default: `Sys.info()[["machine"]]`).
#' @param os_release_path Character scalar path to `/etc/os-release`
#'   (default: `"/etc/os-release"`).
#' @param probe_url_fn Function used to perform 5-second HTTP HEAD probes
#'   (default: `probe_http_head()`).
#' @param bioc_version_fn Optional function returning the active Bioconductor
#'   version string (default: `NULL`, which queries `BiocManager::version()`
#'   after CRAN packages are installed).
#' @param ncpus Optional positive integer scalar forwarded to `resolve_ncpus()`
#'   to configure `options(Ncpus = ...)` during installation (default: `NULL`).
#' @param show_progress Logical scalar controlling progress `message()` notices
#'   (default: `TRUE`).
#'
#' @return A structured step result list with elements `ok`, `status`,
#'   `already_installed`, `installed`, `failed` (named list of `cran`,
#'   `bioconductor`, `github`), `all_failed`, and `message`.
#'
#' @keywords internal
#' @noRd
package_setup <- function(installed_fn = function() rownames(utils::installed.packages()),
                          cran_install_fn = NULL,
                          bioc_install_fn = NULL,
                          github_install_fn = NULL,
                          sysname = Sys.info()[["sysname"]],
                          machine = Sys.info()[["machine"]],
                          os_release_path = "/etc/os-release",
                          probe_url_fn = probe_http_head,
                          bioc_version_fn = NULL,
                          ncpus = NULL,
                          show_progress = TRUE) {
  validate_show_progress(show_progress)

  old_opts <- options(
    "timeout",
    "install.packages.check.source",
    "install.packages.compile.from.source",
    "update.packages.ask",
    "repos",
    "BioC_mirror",
    "HTTPUserAgent",
    "Ncpus"
  )
  on.exit(options(old_opts), add = TRUE)

  resolved_ncpus <- resolve_ncpus(ncpus = ncpus, sysname = sysname)

  current_timeout <- suppressWarnings(as.numeric(getOption("timeout", 60)))
  if (length(current_timeout) != 1L || is.na(current_timeout)) {
    current_timeout <- 60
  }

  # compGenomRData is ~556 MB and can exceed 600s under GitHub throttling
  options(
    timeout = max(current_timeout, 1800),
    install.packages.check.source = "no",
    install.packages.compile.from.source = "never",
    update.packages.ask = FALSE,
    Ncpus = resolved_ncpus
  )

  pkgs <- course_r_packages()
  cran_pkgs <- pkgs$cran
  bioc_pkgs <- pkgs$bioconductor
  github_url <- pkgs$github_url
  github_pkg <- pkgs$github_pkg
  all_required <- c(cran_pkgs, bioc_pkgs, github_pkg)

  if (is.null(cran_install_fn)) {
    cran_install_fn <- function(p) utils::install.packages(p)
  }
  if (is.null(bioc_install_fn)) {
    bioc_install_fn <- function(p) BiocManager::install(p, update = FALSE, ask = FALSE)
  }
  if (is.null(github_install_fn)) {
    github_install_fn <- function(url) {
      if (!requireNamespace("remotes", quietly = TRUE)) {
        utils::install.packages("remotes")
      }
      remotes::install_url(url, upgrade = "never", build = FALSE)
    }
  }

  installed_now <- as.character(installed_fn())
  already_installed <- intersect(all_required, installed_now)

  missing_cran <- setdiff(cran_pkgs, installed_now)
  missing_bioc_init <- setdiff(bioc_pkgs, installed_now)
  missing_github_init <- setdiff(github_pkg, installed_now)
  any_missing <- length(missing_cran) > 0L ||
    length(missing_bioc_init) > 0L ||
    length(missing_github_init) > 0L

  ua <- build_p3m_user_agent()
  call_probe <- function(url) {
    fmls <- names(formals(probe_url_fn))
    if ("user_agent" %in% fmls || "..." %in% fmls) {
      isTRUE(probe_url_fn(url, user_agent = ua))
    } else if (length(fmls) >= 2L) {
      isTRUE(probe_url_fn(url, ua))
    } else {
      isTRUE(probe_url_fn(url))
    }
  }

  ubuntu_codename <- NA_character_
  p3m_eligible <- FALSE

  if (any_missing) {
    ubuntu_codename <- if (identical(sysname, "Linux")) {
      detect_ubuntu_codename(os_release_path = os_release_path)
    } else {
      NA_character_
    }
    p3m_eligible <- identical(sysname, "Linux") &&
      is_p3m_supported_ubuntu(codename = ubuntu_codename, machine = machine)

    current_repos <- getOption("repos")
    cran_default <- "https://cloud.r-project.org"
    p3m_cran_used <- FALSE

    if (cran_repo_needs_default(current_repos) && isTRUE(p3m_eligible)) {
      cran_probe_url <- sprintf(
        "https://p3m.dev/cran/__linux__/%s/latest/src/contrib/PACKAGES",
        ubuntu_codename
      )
      if (call_probe(cran_probe_url)) {
        cran_default <- sprintf("https://p3m.dev/cran/__linux__/%s/latest", ubuntu_codename)
        p3m_cran_used <- TRUE
      } else {
        warning(
          sprintf(
            paste0(
              "Posit Package Manager (p3m.dev) binary CRAN probe failed for Ubuntu '%s'; ",
              "falling back to 'https://cloud.r-project.org' (source builds may take significantly longer)."
            ),
            ubuntu_codename
          ),
          call. = FALSE
        )
      }
    }

    resolved_repos <- resolve_cran_repos(current_repos, default_cran = cran_default)

    if (p3m_cran_used) {
      options(HTTPUserAgent = ua)
      emit_progress_notice(
        sprintf(
          "Using Posit Package Manager binary CRAN repository (%s): %s",
          ubuntu_codename,
          cran_default
        ),
        show_progress = show_progress
      )
    }

    options(repos = resolved_repos)
  }

  stage_diagnostics <- list(
    cran = list(warnings = character(), errors = character()),
    bioconductor = list(warnings = character(), errors = character()),
    github = list(warnings = character(), errors = character())
  )

  installed_cran <- character()
  failed_cran <- character()
  if (length(missing_cran) > 0L) {
    t_cran <- proc.time()[["elapsed"]]
    emit_progress_notice(
      sprintf(
        "Installing %d/%d missing CRAN package(s) (using Ncpus = %d): %s; this may take a few minutes...",
        length(missing_cran),
        length(cran_pkgs),
        resolved_ncpus,
        paste(missing_cran, collapse = ", ")
      ),
      show_progress = show_progress
    )
    stage_diagnostics$cran <- run_pkg_install_stage(
      install_fn = function() cran_install_fn(missing_cran),
      stage_label = "CRAN packages"
    )
    installed_now <- as.character(installed_fn())
    installed_cran <- intersect(missing_cran, installed_now)
    failed_cran <- setdiff(missing_cran, installed_now)
    cran_elapsed <- format_elapsed(proc.time()[["elapsed"]] - t_cran)
    if (length(failed_cran) > 0L) {
      emit_progress_notice(
        sprintf(
          "CRAN packages not installed (finished in %s): %s",
          cran_elapsed,
          paste(failed_cran, collapse = ", ")
        ),
        show_progress = show_progress
      )
    } else {
      emit_progress_notice(
        sprintf(
          "CRAN packages (%d/%d available) done in %s.",
          length(cran_pkgs),
          length(cran_pkgs),
          cran_elapsed
        ),
        show_progress = show_progress
      )
    }
  } else {
    emit_progress_notice(
      sprintf("CRAN packages: %d/%d already installed.", length(cran_pkgs), length(cran_pkgs)),
      show_progress = show_progress
    )
  }

  installed_bioc <- character()
  failed_bioc <- character()
  missing_bioc <- setdiff(bioc_pkgs, installed_now)
  if (length(missing_bioc) > 0L) {
    if (is.null(getOption("BioC_mirror")) && isTRUE(p3m_eligible)) {
      bioc_ver <- if (is.null(bioc_version_fn)) {
        if (requireNamespace("BiocManager", quietly = TRUE)) {
          tryCatch(as.character(BiocManager::version()), error = function(e) NA_character_)
        } else {
          NA_character_
        }
      } else {
        tryCatch(as.character(bioc_version_fn()), error = function(e) NA_character_)
      }

      if (is.character(bioc_ver) && length(bioc_ver) == 1L &&
          !is.na(bioc_ver) && nzchar(bioc_ver)) {
        bioc_probe_url <- sprintf(
          "https://p3m.dev/bioconductor/__linux__/%s/latest/packages/%s/bioc/src/contrib/PACKAGES",
          ubuntu_codename,
          bioc_ver
        )
        if (call_probe(bioc_probe_url)) {
          bioc_mirror <- sprintf(
            "https://p3m.dev/bioconductor/__linux__/%s/latest",
            ubuntu_codename
          )
          options(HTTPUserAgent = ua, BioC_mirror = bioc_mirror)
          emit_progress_notice(
            sprintf(
              "Using Posit Package Manager binary Bioconductor mirror (%s, BioC %s): %s",
              ubuntu_codename,
              bioc_ver,
              bioc_mirror
            ),
            show_progress = show_progress
          )
        } else {
          warning(
            sprintf(
              paste0(
                "Posit Package Manager (p3m.dev) binary Bioconductor probe failed for Ubuntu '%s' (BioC %s); ",
                "falling back to default Bioconductor source builds (installation may take significantly longer)."
              ),
              ubuntu_codename,
              bioc_ver
            ),
            call. = FALSE
          )
        }
      }
    }

    t_bioc <- proc.time()[["elapsed"]]
    emit_progress_notice(
      sprintf(
        "Installing %d/%d missing Bioconductor package(s) (using Ncpus = %d): %s; this may take a few minutes...",
        length(missing_bioc),
        length(bioc_pkgs),
        resolved_ncpus,
        paste(missing_bioc, collapse = ", ")
      ),
      show_progress = show_progress
    )
    stage_diagnostics$bioconductor <- run_pkg_install_stage(
      install_fn = function() bioc_install_fn(missing_bioc),
      stage_label = "Bioconductor packages"
    )
    installed_now <- as.character(installed_fn())
    installed_bioc <- intersect(missing_bioc, installed_now)
    failed_bioc <- setdiff(missing_bioc, installed_now)
    bioc_elapsed <- format_elapsed(proc.time()[["elapsed"]] - t_bioc)
    if (length(failed_bioc) > 0L) {
      emit_progress_notice(
        sprintf(
          "Bioconductor packages not installed (finished in %s): %s",
          bioc_elapsed,
          paste(failed_bioc, collapse = ", ")
        ),
        show_progress = show_progress
      )
    } else {
      emit_progress_notice(
        sprintf(
          "Bioconductor packages (%d/%d available) done in %s.",
          length(bioc_pkgs),
          length(bioc_pkgs),
          bioc_elapsed
        ),
        show_progress = show_progress
      )
    }
  } else {
    emit_progress_notice(
      sprintf("Bioconductor packages: %d/%d already installed.", length(bioc_pkgs), length(bioc_pkgs)),
      show_progress = show_progress
    )
  }

  installed_github <- character()
  failed_github <- character()
  missing_github <- setdiff(github_pkg, installed_now)
  if (length(missing_github) > 0L) {
    gh_source <- resolve_compgenomrdata_url(default_url = github_url)
    gh_url <- gh_source$url
    if (isTRUE(gh_source$is_override)) {
      message(
        sprintf(
          "Using BIOL4315_COMPGENOMRDATA_URL override for '%s': %s",
          github_pkg,
          gh_url
        )
      )
    }
    t_gh <- proc.time()[["elapsed"]]
    emit_progress_notice(
      sprintf(
        "Installing 1/1 GitHub package '%s' from '%s'; this may take a few minutes...",
        github_pkg,
        gh_url
      ),
      show_progress = show_progress
    )
    stage_diagnostics$github <- run_pkg_install_stage(
      install_fn = function() github_install_fn(gh_url),
      stage_label = sprintf("'%s'", github_pkg)
    )
    installed_now <- as.character(installed_fn())
    installed_github <- intersect(missing_github, installed_now)
    failed_github <- setdiff(missing_github, installed_now)
    gh_elapsed <- format_elapsed(proc.time()[["elapsed"]] - t_gh)
    if (length(failed_github) > 0L) {
      emit_progress_notice(
        sprintf(
          "GitHub package not installed (finished in %s): %s",
          gh_elapsed,
          paste(failed_github, collapse = ", ")
        ),
        show_progress = show_progress
      )
    } else {
      emit_progress_notice(
        sprintf("GitHub package '%s' (1/1 available) done in %s.", github_pkg, gh_elapsed),
        show_progress = show_progress
      )
    }
  } else {
    emit_progress_notice(
      sprintf("GitHub package '%s': 1/1 already installed.", github_pkg),
      show_progress = show_progress
    )
  }

  installed_all <- c(installed_cran, installed_bioc, installed_github)
  all_failed <- c(failed_cran, failed_bioc, failed_github)
  ok <- length(all_failed) == 0L

  failure_summary_path <- NA_character_
  failure_excerpt <- ""

  if (ok) {
    emit_progress_notice(
      sprintf("%d/%d required R packages available.", length(all_required), length(all_required)),
      show_progress = show_progress
    )
  } else {
    summary_info <- write_install_failure_summary(
      failed_by_stage = list(
        cran = failed_cran,
        bioconductor = failed_bioc,
        github = failed_github
      ),
      stage_diagnostics = stage_diagnostics
    )
    failure_summary_path <- summary_info$path
    failure_excerpt <- summary_info$excerpt
    if (!is.na(failure_summary_path)) {
      emit_progress_notice(
        sprintf(
          "Package installation failure summary saved to: %s%s",
          failure_summary_path,
          if (nzchar(failure_excerpt)) sprintf(" (root cause(s): %s)", failure_excerpt) else ""
        ),
        show_progress = show_progress
      )
    }
  }

  status <- if (ok) {
    if (length(installed_all) == 0L) "already_installed" else "installed"
  } else {
    "partial_failure"
  }

  msg <- if (ok) {
    if (length(installed_all) == 0L) {
      sprintf("All %d required R packages are already installed.", length(all_required))
    } else {
      sprintf("Installed %d missing R package(s); all %d required packages are available.", length(installed_all), length(all_required))
    }
  } else {
    base_msg <- sprintf(
      "Failed to install %d R package(s): %s",
      length(all_failed),
      paste(all_failed, collapse = ", ")
    )
    if (identical(sysname, "Linux")) {
      base_msg <- paste0(
        base_msg,
        ". On Ubuntu/WSL2, ensure required system libraries are installed ",
        "(build-essential, libcurl4-openssl-dev, libssl-dev, libxml2-dev, etc.; ",
        "see the Ubuntu apt-get install prerequisite list in README.md) and re-run setup."
      )
    }
    if (!is.na(failure_summary_path)) {
      base_msg <- paste0(
        base_msg,
        sprintf(" Failure summary saved to '%s'.", failure_summary_path)
      )
      if (nzchar(failure_excerpt)) {
        base_msg <- paste0(
          base_msg,
          sprintf(" Captured root cause(s): %s", failure_excerpt)
        )
      }
    }
    base_msg
  }

  list(
    ok = ok,
    status = status,
    already_installed = already_installed,
    installed = installed_all,
    failed = list(
      cran = failed_cran,
      bioconductor = failed_bioc,
      github = failed_github
    ),
    all_failed = all_failed,
    failure_summary_path = failure_summary_path,
    message = msg
  )
}
