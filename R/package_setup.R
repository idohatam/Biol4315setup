#' Return Required Course R Packages by Repository Source
#'
#' @return A named list with elements `cran`, `bioconductor`, `github_repo`, and
#'   `github_pkg`.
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
    github_pkg = "compGenomRData"
  )
}

#' Resolve CRAN Repository Configuration Without Overwriting Custom Mirrors
#'
#' Sets `CRAN` to `"https://cloud.r-project.org"` only when missing, `NA`,
#' empty, or `"@CRAN@"`. Preserves any user-configured mirror verbatim.
#'
#' @param repos Current repository vector (default: `getOption("repos")`).
#'
#' @return Named character vector suitable for `options(repos = ...)`.
#'
#' @keywords internal
#' @noRd
resolve_cran_repos <- function(repos = getOption("repos")) {
  if (is.null(repos) || length(repos) == 0L) {
    return(c(CRAN = "https://cloud.r-project.org"))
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
    repos <- c(CRAN = "https://cloud.r-project.org", repos)
  } else {
    cran_val <- repos[[cran_idx]]
    if (is.na(cran_val) || !nzchar(cran_val) || identical(cran_val, "@CRAN@")) {
      repos[[cran_idx]] <- "https://cloud.r-project.org"
    }
  }

  repos
}

#' Install Required BIOL 4315 R Packages from CRAN, Bioconductor, and GitHub
#'
#' Checks installed packages once per stage, installs only missing CRAN,
#' Bioconductor, and GitHub (`compgenomr/compGenomRData`) packages, restores all
#' modified R `options()` via `on.exit()`, and returns a structured status
#' report detailing already-installed, newly-installed, and failed packages.
#'
#' @param installed_fn Function returning a character vector of currently
#'   installed package names (default: `rownames(utils::installed.packages())`).
#' @param cran_install_fn Optional installer function for CRAN packages with
#'   signature `function(pkgs)`.
#' @param bioc_install_fn Optional installer function for Bioconductor packages
#'   with signature `function(pkgs)`.
#' @param github_install_fn Optional installer function for GitHub repositories
#'   with signature `function(repo)`.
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
                          github_install_fn = NULL) {
  old_opts <- options(
    "timeout",
    "install.packages.check.source",
    "install.packages.compile.from.source",
    "update.packages.ask",
    "repos"
  )
  on.exit(options(old_opts), add = TRUE)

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
    repos = resolve_cran_repos(getOption("repos"))
  )

  pkgs <- course_r_packages()
  cran_pkgs <- pkgs$cran
  bioc_pkgs <- pkgs$bioconductor
  github_repo <- pkgs$github_repo
  github_pkg <- pkgs$github_pkg
  all_required <- c(cran_pkgs, bioc_pkgs, github_pkg)

  if (is.null(cran_install_fn)) {
    cran_install_fn <- function(p) utils::install.packages(p)
  }
  if (is.null(bioc_install_fn)) {
    bioc_install_fn <- function(p) BiocManager::install(p, update = FALSE, ask = FALSE)
  }
  if (is.null(github_install_fn)) {
    github_install_fn <- function(repo) {
      if (!requireNamespace("remotes", quietly = TRUE)) {
        utils::install.packages("remotes")
      }
      remotes::install_github(repo, upgrade = "never")
    }
  }

  installed_now <- as.character(installed_fn())
  already_installed <- intersect(all_required, installed_now)

  installed_cran <- character()
  failed_cran <- character()
  missing_cran <- setdiff(cran_pkgs, installed_now)
  if (length(missing_cran) > 0L) {
    message(sprintf("Installing missing CRAN packages (%d): %s", length(missing_cran), paste(missing_cran, collapse = ", ")))
    tryCatch(
      cran_install_fn(missing_cran),
      error = function(e) {
        warning(sprintf("Error while installing CRAN packages: %s", conditionMessage(e)), call. = FALSE)
      }
    )
    installed_now <- as.character(installed_fn())
    installed_cran <- intersect(missing_cran, installed_now)
    failed_cran <- setdiff(missing_cran, installed_now)
    if (length(failed_cran) > 0L) {
      message(sprintf("CRAN packages not installed: %s", paste(failed_cran, collapse = ", ")))
    } else {
      message("All required CRAN packages installed successfully.")
    }
  }

  installed_bioc <- character()
  failed_bioc <- character()
  missing_bioc <- setdiff(bioc_pkgs, installed_now)
  if (length(missing_bioc) > 0L) {
    message(sprintf("Installing missing Bioconductor packages (%d): %s", length(missing_bioc), paste(missing_bioc, collapse = ", ")))
    tryCatch(
      bioc_install_fn(missing_bioc),
      error = function(e) {
        warning(sprintf("Error while installing Bioconductor packages: %s", conditionMessage(e)), call. = FALSE)
      }
    )
    installed_now <- as.character(installed_fn())
    installed_bioc <- intersect(missing_bioc, installed_now)
    failed_bioc <- setdiff(missing_bioc, installed_now)
    if (length(failed_bioc) > 0L) {
      message(sprintf("Bioconductor packages not installed: %s", paste(failed_bioc, collapse = ", ")))
    } else {
      message("All required Bioconductor packages installed successfully.")
    }
  }

  installed_github <- character()
  failed_github <- character()
  missing_github <- setdiff(github_pkg, installed_now)
  if (length(missing_github) > 0L) {
    message(sprintf("Installing GitHub package '%s' from '%s'...", github_pkg, github_repo))
    tryCatch(
      github_install_fn(github_repo),
      error = function(e) {
        warning(sprintf("Error while installing '%s': %s", github_pkg, conditionMessage(e)), call. = FALSE)
      }
    )
    installed_now <- as.character(installed_fn())
    installed_github <- intersect(missing_github, installed_now)
    failed_github <- setdiff(missing_github, installed_now)
    if (length(failed_github) > 0L) {
      message(sprintf("GitHub package not installed: %s", paste(failed_github, collapse = ", ")))
    } else {
      message(sprintf("GitHub package '%s' installed successfully.", github_pkg))
    }
  }

  installed_all <- c(installed_cran, installed_bioc, installed_github)
  all_failed <- c(failed_cran, failed_bioc, failed_github)
  ok <- length(all_failed) == 0L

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
    sprintf("Failed to install %d R package(s): %s", length(all_failed), paste(all_failed, collapse = ", "))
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
    message = msg
  )
}
