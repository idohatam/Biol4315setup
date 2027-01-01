#' Find Nearest Existing Ancestor Directory for a Candidate Path
#'
#' Walks upward from `path` until an existing directory is found, falling back
#' to `~` (if it exists) or `"."`. Strictly read-only.
#'
#' @param path Character scalar target path (may not yet exist).
#'
#' @return Character scalar path to an existing directory.
#'
#' @keywords internal
#' @noRd
nearest_existing_dir <- function(path = "~") {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    path <- "~"
  }

  cur <- path.expand(path)
  if (nchar(cur) > 1L) {
    cur <- sub("[/\\\\]+$", "", cur)
  }

  for (i in seq_len(64L)) {
    if (dir.exists(cur)) {
      return(cur)
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) {
      break
    }
    cur <- parent
  }

  home_dir <- path.expand("~")
  if (dir.exists(home_dir)) {
    return(home_dir)
  }
  "."
}

#' Check Whether `/etc/os-release` Identifies a Debian or Ubuntu Derivative
#'
#' Strictly read-only inspection of `ID` and `ID_LIKE` fields.
#'
#' @param os_release_path Character scalar path to `/etc/os-release`.
#'
#' @return Logical scalar.
#'
#' @keywords internal
#' @noRd
is_debian_like_os <- function(os_release_path = "/etc/os-release") {
  if (!is.character(os_release_path) || length(os_release_path) != 1L ||
      is.na(os_release_path) || !nzchar(os_release_path) ||
      !file.exists(os_release_path) || dir.exists(os_release_path)) {
    return(FALSE)
  }

  lines <- tryCatch(readLines(os_release_path, warn = FALSE), error = function(e) character())
  if (length(lines) == 0L) {
    return(FALSE)
  }

  id_lines <- grep("^[[:space:]]*(ID|ID_LIKE)=", lines, value = TRUE)
  if (length(id_lines) == 0L) {
    return(FALSE)
  }

  any(grepl("\\b(ubuntu|debian)\\b", tolower(id_lines)))
}

#' Parse Installed Package Names from `dpkg-query -s` Output
#'
#' Extracts package names whose stanza reports `Status: install ok installed`.
#'
#' @param output Character vector of lines produced by `dpkg-query -s`.
#'
#' @return Character vector of installed package names.
#'
#' @keywords internal
#' @noRd
parse_dpkg_query_installed <- function(output) {
  if (length(output) == 0L) {
    return(character())
  }

  installed <- character()
  cur_pkg <- NA_character_

  for (raw_line in as.character(output)) {
    line <- trimws(raw_line)
    if (!nzchar(line)) {
      cur_pkg <- NA_character_
      next
    }
    if (grepl("^Package:[[:space:]]*", line)) {
      cur_pkg <- trimws(sub("^Package:[[:space:]]*", "", line))
    } else if (grepl("^Status:[[:space:]]*", line) && !is.na(cur_pkg) && nzchar(cur_pkg)) {
      if (grepl("install ok installed", line, fixed = TRUE)) {
        installed <- c(installed, cur_pkg)
      }
    }
  }

  unique(installed)
}

#' Parse Available Free Disk Space in GiB from `df -Pk` Output
#'
#' Parses POSIX `df -Pk <dir>` output (column 4 = Available 1K-blocks) and
#' returns available space in GiB (`avail_kb / (1024 * 1024)`).
#'
#' @param output Character vector of lines produced by `df -Pk`.
#'
#' @return Numeric scalar GiB or `NA_real_` if output cannot be parsed.
#'
#' @keywords internal
#' @noRd
parse_df_avail_gb <- function(output) {
  if (length(output) == 0L) {
    return(NA_real_)
  }

  lines <- trimws(as.character(output))
  lines <- lines[nzchar(lines)]
  data_lines <- lines[!grepl("^Filesystem([[:space:]]|$)", lines)]
  if (length(data_lines) == 0L) {
    return(NA_real_)
  }

  tokens <- strsplit(data_lines[1L], "[[:space:]]+")[[1L]]
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) < 4L) {
    return(NA_real_)
  }

  pct_idx <- which(grepl("^[0-9]+%$", tokens))
  avail_tok <- if (length(pct_idx) > 0L && pct_idx[1L] >= 2L) {
    tokens[pct_idx[1L] - 1L]
  } else {
    tokens[4L]
  }

  avail_kb <- suppressWarnings(as.numeric(avail_tok))
  if (length(avail_kb) != 1L || is.na(avail_kb) || !is.finite(avail_kb) || avail_kb < 0) {
    return(NA_real_)
  }

  avail_kb / (1024 * 1024)
}

#' Preflight Check: Minimum R Version (>= 4.6.0)
#'
#' @param r_version R version (`numeric_version` or character scalar; default:
#'   `getRversion()`).
#' @param min_version Character scalar minimum recommended R version
#'   (default: `"4.6.0"`).
#'
#' @return Structured preflight check list.
#'
#' @keywords internal
#' @noRd
check_r_version_preflight <- function(r_version = getRversion(),
                                      min_version = "4.6.0") {
  ver <- tryCatch(
    numeric_version(as.character(r_version)[1L]),
    error = function(e) NULL
  )
  min_ver <- numeric_version(min_version)

  if (is.null(ver)) {
    return(list(
      id = "r_version",
      label = "R version",
      ok = TRUE,
      status = "skipped",
      r_version = as.character(r_version)[1L],
      min_version = min_version,
      detail = "Unable to parse R version",
      warning = NA_character_
    ))
  }

  ver_str <- as.character(ver)
  if (ver < min_ver) {
    warn_msg <- sprintf(
      paste0(
        "Detected R %s (< %s). BIOL 4315 targets R %s+ (Ubuntu's default apt ",
        "'r-base' often ships older R 4.3.x, which can fail to install current ",
        "Bioconductor packages). See README.md for instructions to install R %s+ ",
        "(on Ubuntu/WSL2, use the official CRAN Ubuntu APT repository)."
      ),
      ver_str,
      min_version,
      min_version,
      min_version
    )
    return(list(
      id = "r_version",
      label = "R version",
      ok = FALSE,
      status = "warn",
      r_version = ver_str,
      min_version = min_version,
      detail = sprintf("R %s (< %s recommended)", ver_str, min_version),
      warning = warn_msg
    ))
  }

  list(
    id = "r_version",
    label = "R version",
    ok = TRUE,
    status = "ok",
    r_version = ver_str,
    min_version = min_version,
    detail = sprintf("R %s (>= %s)", ver_str, min_version),
    warning = NA_character_
  )
}

#' Preflight Check: macOS Xcode Command Line Tools (`Darwin` Only)
#'
#' @param sysname Character scalar operating system name.
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#'
#' @return Structured preflight check list.
#'
#' @keywords internal
#' @noRd
check_macos_clt_preflight <- function(sysname = Sys.info()[["sysname"]],
                                      runner = NULL) {
  if (!identical(sysname, "Darwin")) {
    return(list(
      id = "macos_clt",
      label = "macOS Xcode CLT",
      ok = TRUE,
      status = "skipped",
      clt_path = NA_character_,
      detail = "Not applicable (non-macOS)",
      warning = NA_character_
    ))
  }

  res <- run_cmd("xcode-select", args = "-p", runner = runner)
  lines <- trimws(as.character(res$output))
  lines <- lines[nzchar(lines)]

  if (isTRUE(res$ok) && length(lines) > 0L) {
    return(list(
      id = "macos_clt",
      label = "macOS Xcode CLT",
      ok = TRUE,
      status = "ok",
      clt_path = lines[1L],
      detail = sprintf("Installed (%s)", lines[1L]),
      warning = NA_character_
    ))
  }

  warn_msg <- paste0(
    "macOS Xcode Command Line Tools were not detected ('xcode-select -p' failed). ",
    "R packages requiring compilation may fail to install. ",
    "Install them in Terminal with: xcode-select --install"
  )

  list(
    id = "macos_clt",
    label = "macOS Xcode CLT",
    ok = FALSE,
    status = "warn",
    clt_path = NA_character_,
    detail = "Missing (xcode-select -p failed)",
    warning = warn_msg
  )
}

#' Preflight Check: Linux / Ubuntu / WSL2 Build Toolchain and Runtime Libraries
#'
#' Strictly read-only probe for core build tools (`gcc`, `g++`, `gfortran`,
#' `make`, `pkg-config`) and representative Ubuntu/Debian `apt` dev/runtime
#' libraries via `dpkg-query -s` (with `ldconfig -p` fallback on non-Debian
#' Linux). Never errors on non-Debian systems or restricted environments.
#'
#' @param sysname Character scalar operating system name.
#' @param which_fn Function used to locate executables on `PATH`
#'   (default: `Sys.which`).
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#' @param os_release_path Character scalar path to `/etc/os-release`.
#' @param file_exists_fn Function used to check `/sbin/ldconfig` existence
#'   when `ldconfig` is not on `PATH` (default: `file.exists`).
#'
#' @return Structured preflight check list.
#'
#' @keywords internal
#' @noRd
check_linux_toolchain_preflight <- function(sysname = Sys.info()[["sysname"]],
                                            which_fn = Sys.which,
                                            runner = NULL,
                                            os_release_path = "/etc/os-release",
                                            file_exists_fn = file.exists) {
  if (!identical(sysname, "Linux")) {
    return(list(
      id = "linux_toolchain",
      label = "Linux toolchain/libs",
      ok = TRUE,
      status = "skipped",
      missing_tools = character(),
      missing_libs = character(),
      lib_probe_method = NA_character_,
      detail = "Not applicable (non-Linux)",
      warning = NA_character_
    ))
  }

  req_tools <- c("gcc", "g++", "gfortran", "make", "pkg-config")
  tool_paths <- vapply(req_tools, function(t) unname(as.character(which_fn(t))[1L]), character(1L))
  tool_paths[is.na(tool_paths)] <- ""
  missing_tools <- req_tools[!nzchar(tool_paths)]

  required_apt_pkgs <- c(
    "libcurl4-openssl-dev",
    "libssl-dev",
    "libxml2-dev",
    "libgsl-dev",
    "libglpk-dev",
    "libfontconfig1-dev",
    "libharfbuzz-dev",
    "libfribidi-dev",
    "libcairo2-dev",
    "libgit2-dev",
    "libpng-dev",
    "libtiff-dev",
    "libjpeg-dev"
  )

  required_so_libs <- c(
    libcurl = "libcurl\\.so",
    libssl = "libssl\\.so",
    libxml2 = "libxml2\\.so",
    libgsl = "libgsl\\.so",
    libglpk = "libglpk\\.so",
    libfontconfig = "libfontconfig\\.so",
    libharfbuzz = "libharfbuzz\\.so",
    libfribidi = "libfribidi\\.so",
    libcairo = "libcairo\\.so",
    libgit2 = "libgit2\\.so",
    libpng = "libpng[0-9]*\\.so",
    libtiff = "libtiff\\.so",
    libjpeg = "libjpeg\\.so"
  )

  missing_libs <- character()
  lib_probe_method <- NA_character_

  debian_like <- is_debian_like_os(os_release_path = os_release_path)
  dpkg_bin <- unname(as.character(which_fn("dpkg-query"))[1L])
  has_dpkg <- !is.na(dpkg_bin) && nzchar(dpkg_bin)

  if (debian_like && has_dpkg) {
    dpkg_res <- run_cmd("dpkg-query", args = c("-s", required_apt_pkgs), runner = runner)
    if (!identical(dpkg_res$status, 127L) &&
        (isTRUE(dpkg_res$ok) || length(dpkg_res$output) > 0L)) {
      lib_probe_method <- "dpkg-query"
      installed_apt <- parse_dpkg_query_installed(dpkg_res$output)
      missing_libs <- setdiff(required_apt_pkgs, installed_apt)
    }
  }

  if (is.na(lib_probe_method)) {
    ldconfig_bin <- unname(as.character(which_fn("ldconfig"))[1L])
    has_ldconfig <- !is.na(ldconfig_bin) && nzchar(ldconfig_bin)
    ldconfig_cmd <- if (has_ldconfig) {
      "ldconfig"
    } else if (isTRUE(file_exists_fn("/sbin/ldconfig"))) {
      "/sbin/ldconfig"
    } else if (!is.null(runner) && !debian_like) {
      "ldconfig"
    } else {
      ""
    }
    if (nzchar(ldconfig_cmd)) {
      ld_res <- run_cmd(ldconfig_cmd, args = "-p", runner = runner)
      if (isTRUE(ld_res$ok) && length(ld_res$output) > 0L) {
        lib_probe_method <- "ldconfig"
        ld_text <- ld_res$output
        missing_libs <- names(required_so_libs)[!vapply(
          required_so_libs,
          function(pat) any(grepl(pat, ld_text)),
          logical(1L)
        )]
      }
    }
  }

  if (length(missing_tools) == 0L && length(missing_libs) == 0L) {
    return(list(
      id = "linux_toolchain",
      label = "Linux toolchain/libs",
      ok = TRUE,
      status = "ok",
      missing_tools = character(),
      missing_libs = character(),
      lib_probe_method = lib_probe_method,
      detail = "Core build tools and required system libraries detected",
      warning = NA_character_
    ))
  }

  parts <- character()
  if (length(missing_tools) > 0L) {
    parts <- c(parts, sprintf("missing build tool(s): %s", paste(missing_tools, collapse = ", ")))
  }
  if (length(missing_libs) > 0L) {
    parts <- c(parts, sprintf("missing system library/package(s): %s", paste(missing_libs, collapse = ", ")))
  }
  summary_text <- paste(parts, collapse = "; ")

  warn_msg <- sprintf(
    paste0(
      "Linux/WSL2 R prerequisite check found %s. ",
      "R package installation or loading may fail without required system libraries. ",
      "On Ubuntu/WSL2, run the 'sudo apt-get update && sudo apt-get install -y ...' ",
      "prerequisite command in README.md before continuing."
    ),
    summary_text
  )

  list(
    id = "linux_toolchain",
    label = "Linux toolchain/libs",
    ok = FALSE,
    status = "warn",
    missing_tools = missing_tools,
    missing_libs = missing_libs,
    lib_probe_method = lib_probe_method,
    detail = summary_text,
    warning = warn_msg
  )
}

#' Preflight Check: Avoid Running R as `root` / `sudo R` (Unix Only)
#'
#' @param sysname Character scalar operating system name.
#' @param effective_user Character scalar effective username
#'   (default: `Sys.info()[["effective_user"]]`).
#' @param sudo_user Character scalar `SUDO_USER` environment variable value.
#' @param uid Optional integer user ID override for deterministic testing.
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#'
#' @return Structured preflight check list.
#'
#' @keywords internal
#' @noRd
check_root_user_preflight <- function(sysname = Sys.info()[["sysname"]],
                                      effective_user = Sys.info()[["effective_user"]],
                                      sudo_user = Sys.getenv("SUDO_USER", unset = ""),
                                      uid = NULL,
                                      runner = NULL) {
  if (identical(sysname, "Windows")) {
    return(list(
      id = "root_user",
      label = "User privileges",
      ok = TRUE,
      status = "skipped",
      is_root = FALSE,
      effective_user = NA_character_,
      sudo_user = NA_character_,
      detail = "Not applicable (Windows)",
      warning = NA_character_
    ))
  }

  eff <- if (is.character(effective_user) && length(effective_user) == 1L && !is.na(effective_user)) {
    trimws(effective_user)
  } else {
    ""
  }
  sudo_u <- if (is.character(sudo_user) && length(sudo_user) == 1L && !is.na(sudo_user)) {
    trimws(sudo_user)
  } else {
    ""
  }

  is_root_name <- identical(eff, "root")

  uid_val <- NA_integer_
  if (!is.null(uid)) {
    uid_val <- suppressWarnings(as.integer(uid)[1L])
  } else if (!is_root_name && (!is.null(runner) || identical(.Platform$OS.type, "unix"))) {
    id_res <- run_cmd("id", args = "-u", runner = runner)
    if (isTRUE(id_res$ok) && length(id_res$output) > 0L) {
      non_empty <- trimws(as.character(id_res$output))
      non_empty <- non_empty[nzchar(non_empty)]
      if (length(non_empty) > 0L) {
        uid_val <- suppressWarnings(as.integer(non_empty[1L]))
      }
    }
  }

  is_root <- is_root_name || (!is.na(uid_val) && identical(uid_val, 0L))

  if (is_root) {
    sudo_note <- if (nzchar(sudo_u)) sprintf(" (SUDO_USER='%s')", sudo_u) else ""
    warn_msg <- sprintf(
      paste0(
        "R is running as root%s (for example via 'sudo R'). Installing Conda or R ",
        "packages as root can leave root-owned files that break later runs as your ",
        "normal user. Exit this session and run R as your normal user account instead."
      ),
      sudo_note
    )
    return(list(
      id = "root_user",
      label = "User privileges",
      ok = FALSE,
      status = "warn",
      is_root = TRUE,
      effective_user = if (nzchar(eff)) eff else "root",
      sudo_user = if (nzchar(sudo_u)) sudo_u else NA_character_,
      detail = sprintf("Running as root%s (avoid 'sudo R')", sudo_note),
      warning = warn_msg
    ))
  }

  list(
    id = "root_user",
    label = "User privileges",
    ok = TRUE,
    status = "ok",
    is_root = FALSE,
    effective_user = if (nzchar(eff)) eff else NA_character_,
    sudo_user = if (nzchar(sudo_u)) sudo_u else NA_character_,
    detail = sprintf("Non-root user (%s)", if (nzchar(eff)) eff else "uid != 0"),
    warning = NA_character_
  )
}

#' Preflight Check: Free Disk Space (>= 3.0 GiB Recommended, Unix Only)
#'
#' Checks available space on the nearest existing ancestor directory of `path`
#' using `df -Pk <dir>` via `run_cmd()`.
#'
#' @param path Character scalar target path (default: `"~"`).
#' @param min_gb Numeric scalar minimum recommended free GiB (default: `3.0`).
#' @param sysname Character scalar operating system name.
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#'
#' @return Structured preflight check list.
#'
#' @keywords internal
#' @noRd
check_disk_space_preflight <- function(path = "~",
                                       min_gb = 3.0,
                                       sysname = Sys.info()[["sysname"]],
                                       runner = NULL) {
  if (identical(sysname, "Windows")) {
    return(list(
      id = "disk_space",
      label = "Free disk space",
      ok = TRUE,
      status = "skipped",
      target_dir = NA_character_,
      avail_gb = NA_real_,
      min_gb = min_gb,
      detail = "Not applicable (Windows)",
      warning = NA_character_
    ))
  }

  target_dir <- nearest_existing_dir(path)
  if (is.null(runner) && !identical(.Platform$OS.type, "unix")) {
    return(list(
      id = "disk_space",
      label = "Free disk space",
      ok = TRUE,
      status = "skipped",
      target_dir = target_dir,
      avail_gb = NA_real_,
      min_gb = min_gb,
      detail = "Unable to run 'df' on non-Unix host",
      warning = NA_character_
    ))
  }

  df_arg <- if (is.null(runner) && grepl("[[:space:]'\"]", target_dir)) {
    shQuote(target_dir)
  } else {
    target_dir
  }

  res <- run_cmd("df", args = c("-Pk", df_arg), runner = runner)
  avail_gb <- if (isTRUE(res$ok)) parse_df_avail_gb(res$output) else NA_real_

  if (is.na(avail_gb)) {
    return(list(
      id = "disk_space",
      label = "Free disk space",
      ok = TRUE,
      status = "skipped",
      target_dir = target_dir,
      avail_gb = NA_real_,
      min_gb = min_gb,
      detail = sprintf("Unable to determine free space at '%s'", target_dir),
      warning = NA_character_
    ))
  }

  if (avail_gb < min_gb) {
    warn_msg <- sprintf(
      paste0(
        "Low free disk space at '%s': %.2f GiB available (< %.1f GiB recommended). ",
        "Miniforge3, Bioconda CLI tools, and BIOL 4315 R packages (including ",
        "compGenomRData) require roughly 3+ GiB of free space. Free up disk space ",
        "before continuing."
      ),
      target_dir,
      avail_gb,
      min_gb
    )
    return(list(
      id = "disk_space",
      label = "Free disk space",
      ok = FALSE,
      status = "warn",
      target_dir = target_dir,
      avail_gb = avail_gb,
      min_gb = min_gb,
      detail = sprintf("%.2f GiB free at '%s' (< %.1f GiB recommended)", avail_gb, target_dir, min_gb),
      warning = warn_msg
    ))
  }

  list(
    id = "disk_space",
    label = "Free disk space",
    ok = TRUE,
    status = "ok",
    target_dir = target_dir,
    avail_gb = avail_gb,
    min_gb = min_gb,
    detail = sprintf("%.2f GiB free at '%s' (>= %.1f GiB)", avail_gb, target_dir, min_gb),
    warning = NA_character_
  )
}

#' Run All Fast, Strictly Read-Only Preflight Checks
#'
#' Shared between `[Step 1/6]` of `conda_whats_installed()` (where findings are
#' emitted as non-blocking warnings) and `biol4315_doctor()`. Performs zero
#' writes, zero downloads, and zero network calls.
#'
#' @param prefix Optional target Conda prefix path used to select the disk-space
#'   check directory (defaults to `"~"` when `NULL`).
#' @param sysname Character scalar operating system name.
#' @param r_version R version to check (default: `getRversion()`).
#' @param min_r_version Character scalar minimum recommended R version
#'   (default: `"4.6.0"`).
#' @param min_disk_gb Numeric scalar minimum recommended free GiB
#'   (default: `3.0`).
#' @param effective_user Character scalar effective username.
#' @param sudo_user Character scalar `SUDO_USER` value.
#' @param uid Optional integer UID override.
#' @param which_fn Function used to locate executables on `PATH`.
#' @param os_release_path Character scalar path to `/etc/os-release`.
#' @param runner Optional subprocess runner injected into `run_cmd()`.
#'
#' @return A list with elements `ok` (logical scalar), `checks` (named list of
#'   the 5 preflight check results), and `warnings` (character vector of warning
#'   messages for failing checks).
#'
#' @keywords internal
#' @noRd
run_preflight_checks <- function(prefix = NULL,
                                 sysname = Sys.info()[["sysname"]],
                                 r_version = getRversion(),
                                 min_r_version = "4.6.0",
                                 min_disk_gb = 3.0,
                                 effective_user = Sys.info()[["effective_user"]],
                                 sudo_user = Sys.getenv("SUDO_USER", unset = ""),
                                 uid = NULL,
                                 which_fn = Sys.which,
                                 os_release_path = "/etc/os-release",
                                 runner = NULL) {
  disk_target <- if (is.character(prefix) && length(prefix) == 1L &&
                     !is.na(prefix) && nzchar(trimws(prefix))) {
    prefix
  } else {
    "~"
  }

  checks <- list(
    r_version = check_r_version_preflight(
      r_version = r_version,
      min_version = min_r_version
    ),
    macos_clt = check_macos_clt_preflight(
      sysname = sysname,
      runner = runner
    ),
    linux_toolchain = check_linux_toolchain_preflight(
      sysname = sysname,
      which_fn = which_fn,
      runner = runner,
      os_release_path = os_release_path
    ),
    root_user = check_root_user_preflight(
      sysname = sysname,
      effective_user = effective_user,
      sudo_user = sudo_user,
      uid = uid,
      runner = runner
    ),
    disk_space = check_disk_space_preflight(
      path = disk_target,
      min_gb = min_disk_gb,
      sysname = sysname,
      runner = runner
    )
  )

  warnings <- vapply(
    checks,
    function(chk) {
      if (!isTRUE(chk$ok) && is.character(chk$warning) &&
          length(chk$warning) == 1L && !is.na(chk$warning) && nzchar(chk$warning)) {
        chk$warning
      } else {
        ""
      }
    },
    character(1L)
  )
  warnings <- unname(warnings[nzchar(warnings)])

  list(
    ok = length(warnings) == 0L,
    checks = checks,
    warnings = warnings
  )
}

#' Build a Clean Base `PATH` with Conda Environment Paths Removed
#'
#' Strips `env_bin` and `condabin` (both raw and normalized forms) from
#' `base_path` so a clean `Rscript` subprocess genuinely verifies whether
#' `.Renviron` exposes the Bioconda tools rather than inheriting the current
#' session's `PATH`.
#'
#' @param base_path Character scalar `PATH` string.
#' @param env_bin Optional character scalar path to `<env_path>/bin`.
#' @param condabin Optional character scalar path to `<prefix>/condabin`.
#'
#' @return Character scalar cleaned `PATH` string.
#'
#' @keywords internal
#' @noRd
strip_conda_from_path <- function(base_path = Sys.getenv("PATH", unset = ""),
                                  env_bin = NULL,
                                  condabin = NULL) {
  fallback <- "/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
  parts <- if (is.character(base_path) && length(base_path) == 1L &&
               !is.na(base_path) && nzchar(base_path)) {
    strsplit(base_path, ":", fixed = TRUE)[[1L]]
  } else {
    character()
  }
  parts <- parts[nzchar(parts)]

  drop_raw <- c(env_bin, condabin)
  drop_raw <- drop_raw[!is.na(drop_raw) & nzchar(drop_raw)]
  drop_norm <- unique(c(
    drop_raw,
    sub("/+$", "", drop_raw),
    vapply(drop_raw, function(p) normalizePath(p, mustWork = FALSE), character(1L))
  ))

  if (length(parts) > 0L && length(drop_norm) > 0L) {
    keep <- vapply(
      parts,
      function(p) {
        p_clean <- if (nchar(p) > 1L) sub("/+$", "", p) else p
        p_norm <- normalizePath(p, mustWork = FALSE)
        !(p %in% drop_norm || p_clean %in% drop_norm || p_norm %in% drop_norm)
      },
      logical(1L)
    )
    parts <- parts[keep]
  }

  if (length(parts) == 0L) {
    return(fallback)
  }

  paste(parts[!duplicated(parts)], collapse = ":")
}

#' Probe Course CLI Tools in a Clean `Rscript` Subprocess Reading `.Renviron`
#'
#' Spawns `Rscript --no-init-file --no-site-file --no-restore --no-save` (never
#' `--vanilla`, which disables `.Renviron`) with `R_ENVIRON_USER` set to
#' `renviron_path` and a cleaned `PATH` (with `env_bin` and `condabin`
#' stripped) to determine whether a fresh R / RStudio session resolves each
#' required CLI tool via `Sys.which()`. Strictly read-only.
#'
#' @param tools Character vector of tool names (default: `course_conda_tools()`).
#' @param renviron_path Character scalar path to the target `.Renviron` file.
#' @param env_bin Optional character scalar path to `<env_path>/bin`.
#' @param condabin Optional character scalar path to `<prefix>/condabin`.
#' @param sysname Character scalar operating system name.
#' @param base_path Character scalar base `PATH` before stripping Conda paths.
#' @param runner Optional subprocess runner for deterministic unit testing.
#'
#' @return A list with elements `ok` (logical), `status` (character scalar),
#'   `resolved` (named character vector of `Sys.which()` outputs), and
#'   `message` (character scalar).
#'
#' @keywords internal
#' @noRd
probe_renviron_tools_subprocess <- function(tools = course_conda_tools(),
                                            renviron_path,
                                            env_bin = NULL,
                                            condabin = NULL,
                                            sysname = Sys.info()[["sysname"]],
                                            base_path = Sys.getenv("PATH", unset = ""),
                                            runner = NULL) {
  empty_res <- stats::setNames(rep("", length(tools)), tools)

  if (identical(sysname, "Windows")) {
    return(list(
      ok = FALSE,
      status = "skipped",
      resolved = empty_res,
      message = "Skipped clean .Renviron subprocess probe on native Windows."
    ))
  }

  if (is.null(runner) && !identical(.Platform$OS.type, "unix")) {
    return(list(
      ok = FALSE,
      status = "skipped",
      resolved = empty_res,
      message = "Skipped clean .Renviron subprocess probe on non-Unix host."
    ))
  }

  renviron_path <- path.expand(renviron_path)

  clean_path <- strip_conda_from_path(
    base_path = base_path,
    env_bin = env_bin,
    condabin = condabin
  )

  rscript_candidate <- file.path(R.home("bin"), "Rscript")
  rscript_bin <- if (file.exists(rscript_candidate)) rscript_candidate else "Rscript"

  expr <- sprintf(
    paste0(
      "tools <- c(%s); ",
      "res <- Sys.which(tools); ",
      "cat(paste('BIOL4315_WHICH', names(res), unname(res), sep = '\\t'), sep = '\\n')"
    ),
    paste(sprintf("'%s'", tools), collapse = ", ")
  )

  raw_args <- c("--no-init-file", "--no-site-file", "--no-restore", "--no-save", "-e", expr)
  raw_env <- c(
    paste0("R_ENVIRON_USER=", renviron_path),
    paste0("PATH=", clean_path)
  )

  if (!is.null(runner)) {
    cmd_res <- run_cmd(
      command = rscript_bin,
      args = raw_args,
      env = raw_env,
      runner = runner
    )
  } else {
    out <- tryCatch(
      suppressWarnings(
        system2(
          command = rscript_bin,
          args = c("--no-init-file", "--no-site-file", "--no-restore", "--no-save", "-e", shQuote(expr)),
          env = c(
            paste0("R_ENVIRON_USER=", shQuote(renviron_path)),
            paste0("PATH=", shQuote(clean_path))
          ),
          stdout = TRUE,
          stderr = TRUE
        )
      ),
      error = function(e) structure(conditionMessage(e), status = 127L)
    )
    status <- attr(out, "status")
    if (is.null(status)) {
      status <- 0L
    }
    cmd_res <- list(
      ok = identical(as.integer(status), 0L),
      status = as.integer(status),
      output = as.character(out)
    )
  }

  if (!isTRUE(cmd_res$ok)) {
    return(list(
      ok = FALSE,
      status = "error",
      resolved = empty_res,
      message = sprintf(
        "Clean Rscript subprocess failed (exit status %d).",
        as.integer(cmd_res$status)
      )
    ))
  }

  resolved <- empty_res
  marker_lines <- grep("^BIOL4315_WHICH\t", cmd_res$output, value = TRUE)
  for (line in marker_lines) {
    parts <- strsplit(line, "\t", fixed = TRUE)[[1L]]
    if (length(parts) >= 2L) {
      tool_name <- parts[2L]
      if (tool_name %in% tools) {
        tool_val <- if (length(parts) >= 3L) {
          paste(parts[seq.int(3L, length(parts))], collapse = "\t")
        } else {
          ""
        }
        resolved[[tool_name]] <- trimws(tool_val)
      }
    }
  }

  list(
    ok = TRUE,
    status = "ok",
    resolved = resolved,
    message = "Clean .Renviron subprocess probe completed."
  )
}

#' Inspect `.Renviron` Metadata Without Exposing Secrets
#'
#' Strictly read-only inspection returning only boolean structural indicators
#' (existence, presence of `Biol4315setup` managed markers, and presence of
#' external or trailing `PATH=` assignments). Never stores or returns raw file
#' lines, tokens, or credentials.
#'
#' @param renviron_path Character scalar path to the `.Renviron` file.
#'
#' @return Named list of structural metadata booleans and `path`.
#'
#' @keywords internal
#' @noRd
doctor_inspect_renviron <- function(renviron_path) {
  start_marker <- "# >>> Biol4315setup initialize >>>"
  end_marker <- "# <<< Biol4315setup initialize <<<"

  exists <- is.character(renviron_path) && length(renviron_path) == 1L &&
    !is.na(renviron_path) && nzchar(renviron_path) &&
    file.exists(renviron_path) && !dir.exists(renviron_path)

  if (!exists) {
    return(list(
      path = renviron_path,
      exists = FALSE,
      has_managed_block = FALSE,
      has_external_path_override = FALSE,
      has_trailing_path_override = FALSE
    ))
  }

  lines <- tryCatch(readLines(renviron_path, warn = FALSE), error = function(e) character())
  trimmed <- trimws(lines)
  start_idx <- which(trimmed == start_marker)
  end_idx <- which(trimmed == end_marker)

  has_block <- length(start_idx) > 0L && length(end_idx) > 0L && start_idx[1L] <= end_idx[1L]

  path_lines <- which(grepl("^[[:space:]]*PATH[[:space:]]*=", lines))
  if (has_block) {
    in_block <- seq.int(start_idx[1L], end_idx[1L])
    ext_path <- setdiff(path_lines, in_block)
    has_external <- length(ext_path) > 0L
    has_trailing <- any(ext_path > end_idx[1L])
  } else {
    has_external <- length(path_lines) > 0L
    has_trailing <- FALSE
  }

  list(
    path = renviron_path,
    exists = TRUE,
    has_managed_block = has_block,
    has_external_path_override = has_external,
    has_trailing_path_override = has_trailing
  )
}

#' Gather Installed `Biol4315setup` Package Metadata (Read-Only)
#'
#' @param pkg Character scalar package name (default: `"Biol4315setup"`).
#' @param pkg_desc_fn Function matching `utils::packageDescription`.
#'
#' @return Named list with `name`, `version`, `remote_ref`, `remote_sha`,
#'   `remote_sha_short`, and `display`.
#'
#' @keywords internal
#' @noRd
doctor_package_info <- function(pkg = "Biol4315setup",
                                pkg_desc_fn = utils::packageDescription) {
  desc <- tryCatch(
    suppressWarnings(pkg_desc_fn(pkg)),
    error = function(e) NULL
  )

  extract_field <- function(field) {
    if (is.list(desc) && !is.null(desc[[field]])) {
      val <- trimws(as.character(desc[[field]])[1L])
      if (!is.na(val) && nzchar(val)) return(val)
    }
    NA_character_
  }

  version <- extract_field("Version")
  if (is.na(version)) {
    version <- "unknown"
  }
  remote_ref <- extract_field("RemoteRef")
  remote_sha <- extract_field("RemoteSha")
  remote_sha_short <- if (!is.na(remote_sha)) substr(remote_sha, 1L, min(7L, nchar(remote_sha))) else NA_character_

  meta_parts <- character()
  if (!is.na(remote_ref)) {
    meta_parts <- c(meta_parts, paste0("ref: ", remote_ref))
  }
  if (!is.na(remote_sha_short)) {
    meta_parts <- c(meta_parts, paste0("sha: ", remote_sha_short))
  }

  display <- if (length(meta_parts) > 0L) {
    sprintf("%s %s (%s)", pkg, version, paste(meta_parts, collapse = ", "))
  } else {
    sprintf("%s %s (local/dev install)", pkg, version)
  }

  list(
    name = pkg,
    version = version,
    remote_ref = remote_ref,
    remote_sha = remote_sha,
    remote_sha_short = remote_sha_short,
    display = display
  )
}

#' Gather Platform Metadata Safely (Including Native Windows, Read-Only)
#'
#' @param sysname Character scalar operating system name.
#' @param machine Character scalar CPU architecture.
#' @param env Named environment vector forwarded to `detect_wsl()`.
#' @param proc_version_path Path to `/proc/version`.
#' @param os_release_path Path to `/etc/os-release`.
#'
#' @return Named list of platform metadata.
#'
#' @keywords internal
#' @noRd
doctor_platform_info <- function(sysname = Sys.info()[["sysname"]],
                                 machine = Sys.info()[["machine"]],
                                 env = Sys.getenv(),
                                 proc_version_path = "/proc/version",
                                 os_release_path = "/etc/os-release") {
  sysname <- if (is.character(sysname) && length(sysname) == 1L && !is.na(sysname)) sysname else "unknown"
  machine <- if (is.character(machine) && length(machine) == 1L && !is.na(machine)) machine else "unknown"

  if (identical(sysname, "Windows")) {
    return(list(
      supported = FALSE,
      sysname = sysname,
      machine = machine,
      os = "windows",
      subdir = NA_character_,
      path_order = NA_character_,
      wsl = list(is_wsl = FALSE, wsl_version = NA_character_, distro = NA_character_),
      ubuntu_codename = NA_character_,
      display = sprintf("Windows %s (unsupported native Windows; use WSL2 Ubuntu)", machine)
    ))
  }

  resolved <- tryCatch(
    resolve_platform(
      sysname = sysname,
      machine = machine,
      env = env,
      proc_version_path = proc_version_path
    ),
    error = function(e) NULL
  )

  wsl_info <- if (!is.null(resolved)) {
    resolved$wsl
  } else {
    detect_wsl(sysname = sysname, env = env, proc_version_path = proc_version_path)
  }

  ubuntu_codename <- if (identical(sysname, "Linux")) {
    detect_ubuntu_codename(os_release_path = os_release_path)
  } else {
    NA_character_
  }

  supported <- !is.null(resolved)
  subdir <- if (supported) resolved$subdir else NA_character_
  path_order <- if (supported) resolved$path_order else NA_character_
  os_label <- if (supported) resolved$os else tolower(sysname)

  extra <- character()
  if (!is.na(subdir)) {
    extra <- c(extra, subdir)
  }
  if (is.list(wsl_info) && isTRUE(wsl_info$is_wsl)) {
    wsl_tag <- paste0("WSL", if (!is.na(wsl_info$wsl_version)) wsl_info$wsl_version else "")
    if (!is.na(wsl_info$distro) && nzchar(wsl_info$distro)) {
      wsl_tag <- paste0(wsl_tag, " / ", wsl_info$distro)
    }
    extra <- c(extra, wsl_tag)
  }
  if (!is.na(ubuntu_codename)) {
    extra <- c(extra, paste0("Ubuntu ", ubuntu_codename))
  }

  display <- if (length(extra) > 0L) {
    sprintf("%s %s (%s)", sysname, machine, paste(extra, collapse = "; "))
  } else {
    sprintf("%s %s (unsupported)", sysname, machine)
  }

  list(
    supported = supported,
    sysname = sysname,
    machine = machine,
    os = os_label,
    subdir = subdir,
    path_order = path_order,
    wsl = wsl_info,
    ubuntu_codename = ubuntu_codename,
    display = display
  )
}

#' Detect Active Bioconductor Version Safely and Strictly Offline (Read-Only)
#'
#' Checks `R_BIOC_VERSION` first, then inspects installed `BiocVersion` package
#' metadata locally via `utils::packageDescription("BiocVersion", fields = "Version")`.
#' Never calls `BiocManager::version()` so zero network calls ever occur.
#'
#' @param bioc_env Character scalar `R_BIOC_VERSION` environment variable value
#'   (default: `Sys.getenv("R_BIOC_VERSION", unset = "")`).
#' @param pkg_desc_fn Function matching `utils::packageDescription`.
#'
#' @return Character scalar Bioconductor version (e.g., `"3.24"`) or
#'   `NA_character_`.
#'
#' @keywords internal
#' @noRd
doctor_bioc_version <- function(bioc_env = Sys.getenv("R_BIOC_VERSION", unset = ""),
                                pkg_desc_fn = utils::packageDescription) {
  if (is.character(bioc_env) && length(bioc_env) == 1L && !is.na(bioc_env)) {
    env_val <- trimws(bioc_env)
    if (nzchar(env_val)) {
      return(env_val)
    }
  }

  ver_raw <- suppressWarnings(
    tryCatch(
      pkg_desc_fn("BiocVersion", fields = "Version"),
      error = function(e) NA_character_
    )
  )

  if (!is.character(ver_raw) || length(ver_raw) != 1L || is.na(ver_raw)) {
    return(NA_character_)
  }
  ver_raw <- trimws(ver_raw)
  if (!nzchar(ver_raw)) {
    return(NA_character_)
  }

  parsed <- tryCatch(
    {
      nv <- numeric_version(ver_raw)
      as.character(nv[, 1:2])
    },
    error = function(e) ver_raw
  )
  if (!is.character(parsed) || length(parsed) != 1L || is.na(parsed) || !nzchar(parsed)) {
    return(NA_character_)
  }
  parsed
}

#' Inspect `.libPaths()` Writability (Read-Only)
#'
#' @param paths Character vector of library paths (default: `.libPaths()`).
#' @param access_fn Function matching `file.access`.
#'
#' @return Named list with `paths`, `writable` (named logical vector), and
#'   `any_writable` (logical scalar).
#'
#' @keywords internal
#' @noRd
doctor_lib_paths <- function(paths = .libPaths(), access_fn = file.access) {
  paths <- as.character(paths)
  if (length(paths) == 0L) {
    return(list(
      paths = character(),
      writable = stats::setNames(logical(), character()),
      any_writable = FALSE
    ))
  }

  writable <- vapply(
    paths,
    function(p) identical(unname(access_fn(p, 2L)), 0L),
    logical(1L)
  )
  names(writable) <- paths

  list(
    paths = paths,
    writable = writable,
    any_writable = any(writable)
  )
}

#' Inspect Conda Prefix, Solver, and Course Environment Status (Read-Only)
#'
#' @param prefix Optional explicit Conda prefix path.
#' @param env_name Character scalar environment name (default: `"biol4315"`).
#' @param dir_exists_fn Function used to check directory existence.
#' @param is_executable_fn Function used to check executable permissions.
#'
#' @return Named list summarizing Conda installation and environment status.
#'
#' @keywords internal
#' @noRd
doctor_conda_status <- function(prefix = NULL,
                                env_name = "biol4315",
                                dir_exists_fn = dir.exists,
                                is_executable_fn = is_executable_file) {
  conda_info <- find_conda_prefix(prefix = prefix)
  env_path <- file.path(conda_info$prefix, "envs", env_name)
  env_bin <- file.path(env_path, "bin")
  condabin <- file.path(conda_info$prefix, "condabin")
  env_exists <- isTRUE(dir_exists_fn(file.path(env_path, "conda-meta")))

  solver_name <- "none"
  solver_bin <- NA_character_
  if (isTRUE(conda_info$found)) {
    if (!is.na(conda_info$mamba_bin) && nzchar(conda_info$mamba_bin) &&
        isTRUE(is_executable_fn(conda_info$mamba_bin))) {
      solver_name <- "mamba"
      solver_bin <- conda_info$mamba_bin
    } else if (!is.na(conda_info$conda_bin) && nzchar(conda_info$conda_bin)) {
      solver_name <- "conda"
      solver_bin <- conda_info$conda_bin
    }
  }

  list(
    found = isTRUE(conda_info$found),
    prefix = conda_info$prefix,
    source = conda_info$source,
    conda_bin = conda_info$conda_bin,
    mamba_bin = conda_info$mamba_bin,
    solver = solver_name,
    solver_bin = solver_bin,
    env_name = env_name,
    env_path = env_path,
    env_bin = env_bin,
    condabin = condabin,
    env_exists = env_exists
  )
}

#' Inspect Course CLI Tools Across Disk, Live Session, and Clean `.Renviron`
#'
#' @param env_bin Character scalar path to `<env_path>/bin`.
#' @param condabin Character scalar path to `<prefix>/condabin`.
#' @param renviron_path Character scalar path to `.Renviron`.
#' @param sysname Character scalar operating system name.
#' @param tools Character vector of course CLI tool names.
#' @param is_executable_fn Function used to verify executable files on disk.
#' @param which_fn Function used to inspect live session `PATH`
#'   (default: `Sys.which`).
#' @param subprocess_probe_fn Function performing clean-subprocess `.Renviron`
#'   `Sys.which()` verification (default: `probe_renviron_tools_subprocess()`).
#'
#' @return Named list describing per-tool statuses and overall diagnosis.
#'
#' @keywords internal
#' @noRd
doctor_cli_tools_status <- function(env_bin,
                                    condabin,
                                    renviron_path,
                                    sysname = Sys.info()[["sysname"]],
                                    tools = course_conda_tools(),
                                    is_executable_fn = is_executable_file,
                                    which_fn = Sys.which,
                                    subprocess_probe_fn = probe_renviron_tools_subprocess) {
  renv_meta <- doctor_inspect_renviron(renviron_path)

  on_disk <- vapply(
    tools,
    function(t) {
      if (is.character(env_bin) && length(env_bin) == 1L && !is.na(env_bin) && nzchar(env_bin)) {
        isTRUE(is_executable_fn(file.path(env_bin, t)))
      } else {
        FALSE
      }
    },
    logical(1L)
  )
  names(on_disk) <- tools

  session_which <- vapply(
    tools,
    function(t) {
      val <- unname(as.character(which_fn(t))[1L])
      if (is.na(val)) "" else val
    },
    character(1L)
  )
  names(session_which) <- tools
  in_session <- nzchar(session_which)
  names(in_session) <- tools

  subproc <- subprocess_probe_fn(
    tools = tools,
    renviron_path = renviron_path,
    env_bin = env_bin,
    condabin = condabin,
    sysname = sysname
  )

  renviron_which <- stats::setNames(rep("", length(tools)), tools)
  if (is.list(subproc) && is.character(subproc$resolved)) {
    for (t in tools) {
      if (t %in% names(subproc$resolved)) {
        v <- unname(subproc$resolved[[t]])
        if (!is.na(v)) renviron_which[[t]] <- v
      }
    }
  }
  in_renviron <- nzchar(renviron_which)
  names(in_renviron) <- tools

  subproc_ran <- is.list(subproc) && isTRUE(subproc$ok)

  per_tool_status <- vapply(
    tools,
    function(t) {
      if (!isTRUE(on_disk[[t]])) {
        return("missing_on_disk")
      }
      if (subproc_ran) {
        if (!isTRUE(in_renviron[[t]])) {
          return("renviron_missing_or_override")
        }
        if (!isTRUE(in_session[[t]])) {
          return("restart_needed")
        }
        return("ok")
      }
      if (isTRUE(in_session[[t]])) "ok" else "missing_in_session"
    },
    character(1L)
  )
  names(per_tool_status) <- tools

  missing_on_disk <- tools[per_tool_status == "missing_on_disk"]
  renviron_broken <- tools[per_tool_status == "renviron_missing_or_override"]
  restart_needed <- tools[per_tool_status == "restart_needed"]

  diagnosis_code <- if (identical(sysname, "Windows")) {
    "unsupported_windows"
  } else if (length(missing_on_disk) > 0L) {
    "missing_on_disk"
  } else if (length(renviron_broken) > 0L) {
    "renviron_missing_or_override"
  } else if (length(restart_needed) > 0L) {
    "restart_needed"
  } else if (!subproc_ran) {
    if (all(in_session)) "ok_unverified_subprocess" else "missing_in_session"
  } else {
    "ok"
  }

  diagnosis_msg <- switch(
    diagnosis_code,
    unsupported_windows = "Native Windows cannot run Bioconda CLI tools; install and run inside WSL2 Ubuntu.",
    missing_on_disk = sprintf(
      "Missing on disk in '%s': %s. Run Biol4315setup::conda_whats_installed() to install missing CLI tools.",
      env_bin,
      paste(missing_on_disk, collapse = ", ")
    ),
    renviron_missing_or_override = {
      override_hint <- if (isTRUE(renv_meta$has_trailing_path_override)) {
        " A later PATH= line in .Renviron appears after the Biol4315setup block and overrides it."
      } else if (!isTRUE(renv_meta$exists) || !isTRUE(renv_meta$has_managed_block)) {
        " The Biol4315setup managed PATH block is missing from .Renviron."
      } else {
        " Check .Renviron for a conflicting PATH= override."
      }
      sprintf(
        paste0(
          "Tool(s) installed on disk, NOT visible in fresh .Renviron session (%s):%s ",
          "Re-run Biol4315setup::conda_whats_installed() or inspect '%s'."
        ),
        paste(renviron_broken, collapse = ", "),
        override_hint,
        renviron_path
      )
    },
    restart_needed = sprintf(
      paste0(
        "Tool(s) installed on disk and visible in fresh .Renviron session, ",
        "but missing in the current session (%s) -> restart R / RStudio to pick up PATH."
      ),
      paste(restart_needed, collapse = ", ")
    ),
    ok = sprintf("All %d/%d CLI tools are installed and visible in both live and fresh .Renviron sessions.", length(tools), length(tools)),
    ok_unverified_subprocess = sprintf("All %d/%d CLI tools are installed and visible in the live session (fresh .Renviron probe did not complete).", length(tools), length(tools)),
    "Some CLI tools are not visible in the live session."
  )

  list(
    ok = identical(diagnosis_code, "ok"),
    tools = tools,
    on_disk = on_disk,
    session_which = session_which,
    in_session = in_session,
    renviron_which = renviron_which,
    in_renviron = in_renviron,
    subprocess = list(
      ok = subproc_ran,
      status = if (is.list(subproc) && !is.null(subproc$status)) subproc$status else "error",
      message = if (is.list(subproc) && !is.null(subproc$message)) subproc$message else ""
    ),
    renviron = renv_meta,
    per_tool_status = per_tool_status,
    missing_on_disk = missing_on_disk,
    renviron_broken = renviron_broken,
    restart_needed = restart_needed,
    diagnosis = diagnosis_code,
    diagnosis_message = diagnosis_msg
  )
}

#' Inspect Course R Packages for Installed Status and `requireNamespace()` Loadability
#'
#' Distinguishes `ok` (installed and loadable), `missing` (not installed), and
#' `load_failed` (installed on disk, but `requireNamespace()` failed — e.g., an
#' unpacked P3M binary missing a Linux runtime `.so` library). Strictly
#' read-only.
#'
#' @param installed_fn Function returning character vector of installed package
#'   names (default: `rownames(utils::installed.packages())`).
#' @param require_ns_fn Function taking a package name and returning logical
#'   loadability (default: `requireNamespace(pkg, quietly = TRUE)` wrapped with
#'   message/warning suppression).
#'
#' @return Named list with `ok`, `total`, `ok_pkgs`, `missing`, `load_failed`,
#'   and `status` (named character vector).
#'
#' @keywords internal
#' @noRd
doctor_r_packages_status <- function(installed_fn = function() rownames(utils::installed.packages()),
                                     require_ns_fn = function(pkg) {
                                       suppressMessages(
                                         suppressPackageStartupMessages(
                                           suppressWarnings(
                                             requireNamespace(pkg, quietly = TRUE)
                                           )
                                         )
                                       )
                                     }) {
  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)

  installed_now <- tryCatch(as.character(installed_fn()), error = function(e) character())
  status_vec <- stats::setNames(rep("missing", length(all_pkgs)), all_pkgs)

  for (pkg in all_pkgs) {
    if (pkg %in% installed_now) {
      loaded <- tryCatch(isTRUE(require_ns_fn(pkg)), error = function(e) FALSE)
      status_vec[[pkg]] <- if (loaded) "ok" else "load_failed"
    }
  }

  ok_pkgs <- all_pkgs[status_vec == "ok"]
  missing_pkgs <- all_pkgs[status_vec == "missing"]
  load_failed_pkgs <- all_pkgs[status_vec == "load_failed"]

  list(
    ok = length(missing_pkgs) == 0L && length(load_failed_pkgs) == 0L,
    total = length(all_pkgs),
    ok_pkgs = ok_pkgs,
    missing = missing_pkgs,
    load_failed = load_failed_pkgs,
    status = status_vec
  )
}

#' Format Plain-Text, Secret-Free Diagnostic Card Lines for `biol4315_doctor()`
#'
#' Produces compact plain-text lines with zero carriage returns (`\r`), zero
#' ANSI escape sequences, and zero raw `.Renviron` contents or credentials.
#'
#' @param result Structured diagnostic list assembled by `biol4315_doctor()`.
#'
#' @return Character vector of plain-text lines.
#'
#' @keywords internal
#' @noRd
format_doctor_card <- function(result) {
  bioc_str <- if (!is.na(result$bioc_version) && nzchar(result$bioc_version)) {
    paste0("Bioconductor ", result$bioc_version)
  } else {
    "Bioconductor (not installed)"
  }

  lines <- c(
    "=== BIOL 4315 Environment Doctor (read-only) ===",
    sprintf("Package:      %s", result$package$display),
    sprintf("Platform:     %s", result$platform$display),
    sprintf("R / BioC:     R %s | %s", result$r_version, bioc_str),
    ".libPaths():"
  )

  if (length(result$lib_paths$paths) == 0L) {
    lines <- c(lines, "  [WARN] (no library paths detected)")
  } else {
    for (p in result$lib_paths$paths) {
      is_w <- isTRUE(result$lib_paths$writable[[p]])
      tag <- if (is_w) "[OK]" else "[RO]"
      lbl <- if (is_w) "writable" else "read-only"
      lines <- c(lines, sprintf("  %s %s (%s)", tag, p, lbl))
    }
    if (!isTRUE(result$lib_paths$any_writable)) {
      lines <- c(lines, "  [WARN] No writable R library path found in .libPaths().")
    }
  }

  lines <- c(lines, "", "Preflight Checks:")
  for (chk in result$preflight$checks) {
    tag <- switch(
      chk$status,
      ok = "[OK]  ",
      warn = "[WARN]",
      skipped = "[SKIP]",
      "[INFO]"
    )
    lines <- c(lines, sprintf("  %s %s: %s", tag, chk$label, chk$detail))
  }

  conda <- result$conda
  renv <- result$cli_tools$renviron
  renv_state <- if (isTRUE(renv$exists)) {
    block_str <- if (isTRUE(renv$has_managed_block)) "present" else "missing"
    extra <- if (isTRUE(renv$has_trailing_path_override)) {
      "; WARNING: trailing PATH= override detected"
    } else if (isTRUE(renv$has_external_path_override)) {
      "; note: additional PATH= line present"
    } else {
      ""
    }
    sprintf("exists; Biol4315setup block: %s%s", block_str, extra)
  } else {
    "not found"
  }

  solver_str <- if (identical(conda$solver, "none")) {
    "none"
  } else {
    sprintf("%s (%s)", conda$solver, conda$solver_bin)
  }
  prefix_str <- if (isTRUE(conda$found)) {
    sprintf("%s (found; source: %s)", conda$prefix, conda$source)
  } else {
    sprintf("%s (not found; source: %s)", conda$prefix, conda$source)
  }
  env_str <- sprintf(
    "%s -> %s (%s)",
    conda$env_name,
    conda$env_path,
    if (isTRUE(conda$env_exists)) "present" else "missing"
  )

  lines <- c(
    lines,
    "",
    "Conda / Environment:",
    sprintf("  Prefix:     %s", prefix_str),
    sprintf("  Solver:     %s", solver_str),
    sprintf("  Env:        %s", env_str),
    sprintf("  .Renviron:  %s (%s)", renv$path, renv_state)
  )

  cli <- result$cli_tools
  n_tools <- length(cli$tools)
  n_disk <- sum(cli$on_disk)
  n_sess <- sum(cli$in_session)
  n_renv <- if (isTRUE(cli$subprocess$ok)) sum(cli$in_renviron) else NA_integer_
  renv_hdr <- if (is.na(n_renv)) {
    sprintf("fresh .Renviron=%s", cli$subprocess$status)
  } else {
    sprintf("%d/%d in fresh .Renviron", n_renv, n_tools)
  }

  lines <- c(
    lines,
    "",
    sprintf(
      "CLI Tools (%d/%d on disk, %d/%d in session, %s):",
      n_disk,
      n_tools,
      n_sess,
      n_tools,
      renv_hdr
    )
  )
  for (t in cli$tools) {
    d_lbl <- if (isTRUE(cli$on_disk[[t]])) "OK  " else "MISS"
    s_lbl <- if (isTRUE(cli$in_session[[t]])) "OK  " else "MISS"
    r_lbl <- if (!isTRUE(cli$subprocess$ok)) {
      "SKIP"
    } else if (isTRUE(cli$in_renviron[[t]])) {
      "OK  "
    } else {
      "MISS"
    }
    lines <- c(
      lines,
      sprintf("  %-10s  disk=%s  session=%s  renviron=%s", t, d_lbl, s_lbl, r_lbl)
    )
  }
  lines <- c(lines, sprintf("  Diagnosis:  %s", cli$diagnosis_message))

  rp <- result$r_packages
  lines <- c(
    lines,
    "",
    sprintf(
      "Course R Packages (%d/%d loadable, %d missing, %d load_failed):",
      length(rp$ok_pkgs),
      rp$total,
      length(rp$missing),
      length(rp$load_failed)
    )
  )
  if (isTRUE(rp$ok)) {
    lines <- c(lines, sprintf("  [OK] All %d required course R packages are installed and loadable.", rp$total))
  } else {
    if (length(rp$missing) > 0L) {
      lines <- c(lines, sprintf("  [MISS] Missing (%d): %s", length(rp$missing), paste(rp$missing, collapse = ", ")))
    }
    if (length(rp$load_failed) > 0L) {
      lines <- c(
        lines,
        sprintf("  [FAIL] Installed but failed to load (%d): %s", length(rp$load_failed), paste(rp$load_failed, collapse = ", ")),
        "         (On Linux/WSL2, this often indicates missing runtime .so libraries; run the README.md apt-get install command.)"
      )
    }
  }

  overall_lbl <- if (isTRUE(result$ok)) "OK" else "ISSUES FOUND"
  lines <- c(lines, sprintf("=== Overall: %s ===", overall_lbl))

  # Guarantee zero CR or ANSI escape sequences
  lines <- gsub("\r", "", lines, fixed = TRUE)
  lines <- gsub("\033\\[[0-9;]*[A-Za-z]", "", lines)
  lines
}

#' Diagnose the BIOL 4315 Computational Environment (Strictly Read-Only)
#'
#' Runs a fast, strictly read-only diagnostic check of the BIOL 4315 software
#' environment and prints a compact, plain-text, copy-pasteable status card
#' suitable for Week 1 lab troubleshooting. Makes zero network calls, zero
#' downloads, and zero filesystem or dotfile mutations, and never prints
#' secrets or raw `.Renviron` contents.
#'
#' @param prefix Optional character scalar giving an explicit Conda root prefix
#'   to inspect. When `NULL` (default), uses the same read-only discovery order
#'   as `conda_whats_installed()` (`~/miniforge3`, `~/miniconda3`,
#'   `~/mambaforge`, then `PATH`).
#' @param env_name Character scalar naming the dedicated Conda environment
#'   under `<prefix>/envs/<env_name>` (default: `"biol4315"`).
#' @param renviron_path Optional character scalar overriding the `.Renviron`
#'   file inspected by the clean-subprocess restart check. When `NULL`
#'   (default), uses `R_ENVIRON_USER` if set or `~/.Renviron`.
#'
#' @return Invisibly returns a structured named list containing:
#' \describe{
#'   \item{`ok`}{Logical scalar indicating whether all checks passed.}
#'   \item{`package`}{`Biol4315setup` version and remote ref/SHA metadata.}
#'   \item{`platform`}{Host OS, architecture, Conda subdir, and WSL metadata.}
#'   \item{`r_version`}{Character scalar current R version.}
#'   \item{`bioc_version`}{Character scalar Bioconductor version (or `NA`).}
#'   \item{`lib_paths`}{`.libPaths()` entries and per-path writability.}
#'   \item{`preflight`}{Results of fast preflight checks (R `< 4.6`, macOS
#'     Xcode CLT, Ubuntu/WSL2 `apt` toolchain/libraries, `sudo R`/root user,
#'     and `< 3 GB` free disk space).}
#'   \item{`conda`}{Detected Conda prefix, source, solver (`mamba`/`conda`),
#'     and `<env_name>` environment status.}
#'   \item{`cli_tools`}{On-disk, live-session, and clean-subprocess `.Renviron`
#'     `Sys.which()` status and diagnosis for all 5 course CLI tools.}
#'   \item{`r_packages`}{Installed and `requireNamespace()` loadability status
#'     for all 28 course R packages (`ok`, `missing`, `load_failed`).}
#'   \item{`card_lines`}{Character vector of plain-text lines printed to the
#'     console.}
#' }
#'
#' @details
#' For the 5 course Bioconda CLI tools (`hisat2`, `samtools`, `bowtie2`, `bwa`,
#' `wget`), `biol4315_doctor()` checks three views:
#' \enumerate{
#'   \item Executable presence on disk under `<prefix>/envs/<env_name>/bin`.
#'   \item Visibility in the current live R session via `Sys.which()`.
#'   \item Visibility in a clean `Rscript` subprocess (`--no-init-file
#'     --no-site-file --no-restore --no-save`, never `--vanilla`) reading the
#'     target `.Renviron` file with Conda directories stripped from the
#'     inherited `PATH`.
#' }
#' This distinguishes tools that simply require restarting R / RStudio from
#' missing or overridden `.Renviron` `PATH` entries.
#'
#' For the 28 course R packages, `biol4315_doctor()` checks both installation
#' presence and `requireNamespace(pkg, quietly = TRUE)` loadability so unpacked
#' binary packages missing Linux runtime `.so` shared libraries are explicitly
#' reported as `load_failed` rather than healthy.
#'
#' Native Windows sessions are handled gracefully without raising an error or
#' invoking Unix-only commands, printing WSL2 Ubuntu setup guidance instead.
#'
#' @examples
#' \dontrun{
#'   # Print a copy-pasteable diagnostic card for the default user environment
#'   biol4315_doctor()
#'
#'   # Inspect an isolated Conda prefix and custom .Renviron file
#'   diag <- biol4315_doctor(
#'     prefix = "/tmp/biol4315-conda",
#'     renviron_path = "/tmp/biol4315.Renviron"
#'   )
#'   diag$ok
#' }
#'
#' @export
biol4315_doctor <- function(prefix = NULL,
                            env_name = "biol4315",
                            renviron_path = NULL) {
  if (!is.character(env_name) || length(env_name) != 1L || is.na(env_name) ||
      !nzchar(env_name) || grepl("[[:space:]/\\\\]", env_name)) {
    stop(
      sprintf(
        "'env_name' must be a single non-empty name without whitespace or path separators: '%s'.",
        as.character(env_name)[1L]
      ),
      call. = FALSE
    )
  }

  pkg_info <- doctor_package_info("Biol4315setup")
  platform_info <- doctor_platform_info()
  r_ver <- as.character(getRversion())
  bioc_ver <- doctor_bioc_version()
  lib_info <- doctor_lib_paths()
  resolved_renv <- resolve_renviron_path(renviron_path)

  conda_info <- doctor_conda_status(prefix = prefix, env_name = env_name)
  preflight_info <- run_preflight_checks(
    prefix = if (!is.null(prefix)) prefix else conda_info$prefix,
    sysname = platform_info$sysname,
    r_version = r_ver
  )

  cli_info <- doctor_cli_tools_status(
    env_bin = conda_info$env_bin,
    condabin = conda_info$condabin,
    renviron_path = resolved_renv,
    sysname = platform_info$sysname
  )

  r_pkg_info <- doctor_r_packages_status()

  overall_ok <- isTRUE(platform_info$supported) &&
    isTRUE(lib_info$any_writable) &&
    isTRUE(preflight_info$ok) &&
    isTRUE(conda_info$found) &&
    isTRUE(conda_info$env_exists) &&
    isTRUE(cli_info$ok) &&
    isTRUE(r_pkg_info$ok)

  result <- list(
    ok = overall_ok,
    package = pkg_info,
    platform = platform_info,
    r_version = r_ver,
    bioc_version = bioc_ver,
    lib_paths = lib_info,
    preflight = preflight_info,
    conda = conda_info,
    cli_tools = cli_info,
    r_packages = r_pkg_info
  )

  card_lines <- format_doctor_card(result)
  result$card_lines <- card_lines
  cat(card_lines, sep = "\n")

  invisible(result)
}
