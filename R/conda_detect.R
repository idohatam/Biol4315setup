#' Check Whether a File Exists and Is Executable
#'
#' @param path Character scalar file path.
#'
#' @return Logical scalar indicating whether `path` exists and has execute
#'   permission.
#'
#' @keywords internal
#' @noRd
is_executable_file <- function(path) {
  is.character(path) &&
    length(path) == 1L &&
    !is.na(path) &&
    nzchar(path) &&
    file.exists(path) &&
    !dir.exists(path) &&
    identical(unname(file.access(path, mode = 1L)), 0L)
}

#' Detect an Existing Conda Installation Prefix
#'
#' When `prefix` is provided, inspects only that exact prefix with zero fallback
#' to home directories or `PATH`. When `prefix` is `NULL`, probes standard user
#' locations (`~/miniforge3`, `~/miniconda3`, `~/mambaforge`) and then `PATH`
#' via `which_fn("conda")`.
#'
#' @param prefix Optional character scalar specifying an explicit Conda root
#'   prefix to inspect or install into.
#' @param which_fn Function used to locate executables on `PATH` (default:
#'   `Sys.which`).
#' @param file_exists_fn Function used to check file existence (default:
#'   `file.exists`).
#' @param is_executable_fn Function used to check executable permissions
#'   (default: [is_executable_file()]).
#'
#' @return A list with elements `found` (logical), `prefix` (character scalar),
#'   `conda_bin` (character scalar or `NA_character_`), `mamba_bin` (character
#'   scalar or `NA_character_`), and `source` (character scalar).
#'
#' @keywords internal
#' @noRd
find_conda_prefix <- function(prefix = NULL,
                              which_fn = Sys.which,
                              file_exists_fn = file.exists,
                              is_executable_fn = is_executable_file) {
  normalize_prefix <- function(p) {
    p <- path.expand(p)
    if (nchar(p) > 1L) {
      p <- sub("/+$", "", p)
    }
    p
  }

  inspect_prefix <- function(cand_prefix, source_label) {
    cand_prefix <- normalize_prefix(cand_prefix)
    conda_bin <- file.path(cand_prefix, "bin", "conda")
    mamba_bin <- file.path(cand_prefix, "bin", "mamba")
    conda_found <- isTRUE(file_exists_fn(conda_bin))
    mamba_found <- isTRUE(is_executable_fn(mamba_bin))
    list(
      found = conda_found,
      prefix = cand_prefix,
      conda_bin = if (conda_found) conda_bin else NA_character_,
      mamba_bin = if (mamba_found) mamba_bin else NA_character_,
      source = source_label
    )
  }

  if (!is.null(prefix)) {
    if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix)) {
      stop("'prefix' must be NULL or a single non-empty character string.", call. = FALSE)
    }
    return(inspect_prefix(prefix, "explicit_prefix"))
  }

  candidates <- c("~/miniforge3", "~/miniconda3", "~/mambaforge")
  for (cand in candidates) {
    res <- inspect_prefix(cand, cand)
    if (isTRUE(res$found)) {
      return(res)
    }
  }

  conda_on_path <- unname(which_fn("conda"))
  if (is.character(conda_on_path) && length(conda_on_path) == 1L &&
      !is.na(conda_on_path) && nzchar(conda_on_path)) {
    path_candidates <- unique(c(
      conda_on_path,
      normalizePath(conda_on_path, mustWork = FALSE)
    ))
    for (bin_path in path_candidates) {
      parent_name <- basename(dirname(bin_path))
      if (parent_name %in% c("bin", "condabin")) {
        cand_prefix <- dirname(dirname(bin_path))
        res <- inspect_prefix(cand_prefix, "PATH")
        if (isTRUE(res$found)) {
          return(res)
        }
      }
    }
  }

  list(
    found = FALSE,
    prefix = normalize_prefix("~/miniforge3"),
    conda_bin = NA_character_,
    mamba_bin = NA_character_,
    source = "default"
  )
}

#' Resolve the Preferred Solver Executable (`mamba` or `conda`)
#'
#' Prefers `<prefix>/bin/mamba` when present and executable for environment
#' creation and package installation, falling back to `<prefix>/bin/conda`.
#'
#' @param conda_info List containing `conda_bin` and optionally `mamba_bin`.
#' @param is_executable_fn Function used to verify executable permissions.
#'
#' @return Character scalar path to the solver executable.
#'
#' @keywords internal
#' @noRd
resolve_conda_solver <- function(conda_info, is_executable_fn = is_executable_file) {
  mamba_bin <- conda_info$mamba_bin
  if (is.character(mamba_bin) && length(mamba_bin) == 1L &&
      !is.na(mamba_bin) && nzchar(mamba_bin) &&
      isTRUE(is_executable_fn(mamba_bin))) {
    return(mamba_bin)
  }

  resolve_conda_bin(conda_info)
}

#' Resolve the `conda` Executable Path
#'
#' Always returns `<prefix>/bin/conda` (never `mamba`), required for operations
#' such as `conda init` (Mamba 2.x compatibility) and `conda list`.
#'
#' @param conda_info List containing `conda_bin`.
#'
#' @return Character scalar path to `<prefix>/bin/conda`.
#'
#' @keywords internal
#' @noRd
resolve_conda_bin <- function(conda_info) {
  conda_bin <- conda_info$conda_bin
  if (!is.character(conda_bin) || length(conda_bin) != 1L ||
      is.na(conda_bin) || !nzchar(conda_bin)) {
    stop("No valid 'conda' executable was found in Conda metadata.", call. = FALSE)
  }
  conda_bin
}
