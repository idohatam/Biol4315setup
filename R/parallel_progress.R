#' Validate `show_progress` Logical Flag
#'
#' @param show_progress Candidate value for `show_progress`.
#'
#' @return Invisibly returns `show_progress`.
#'
#' @keywords internal
#' @noRd
validate_show_progress <- function(show_progress) {
  if (!is.logical(show_progress) || length(show_progress) != 1L || is.na(show_progress)) {
    stop("'show_progress' must be a single non-NA logical value (TRUE or FALSE).", call. = FALSE)
  }
  invisible(show_progress)
}

#' Format Elapsed Duration in Seconds
#'
#' @param seconds Numeric elapsed duration in seconds.
#'
#' @return Character scalar formatted as `"%.1fs"`.
#'
#' @keywords internal
#' @noRd
format_elapsed <- function(seconds) {
  secs <- suppressWarnings(as.numeric(seconds))
  if (length(secs) != 1L || is.na(secs) || !is.finite(secs)) {
    secs <- 0
  }
  sprintf("%.1fs", max(0, secs))
}

#' Emit a Coarse `[Step X/Y]` Progress Banner
#'
#' Uses plain-newline `message()` only (no carriage returns, no ANSI escape
#' sequences, no `cat()` stdout output).
#'
#' @param step Integer current step number.
#' @param total Integer total number of steps.
#' @param label Character scalar description of the step.
#' @param show_progress Logical scalar controlling progress output.
#'
#' @return Invisibly returns `NULL`.
#'
#' @keywords internal
#' @noRd
emit_step_banner <- function(step, total, label, show_progress = TRUE) {
  if (isTRUE(show_progress)) {
    message(sprintf("[Step %d/%d] %s", as.integer(step), as.integer(total), label))
  }
  invisible(NULL)
}

#' Emit a Plain-Newline Progress Notice
#'
#' @param text Character scalar message text.
#' @param show_progress Logical scalar controlling progress output.
#'
#' @return Invisibly returns `NULL`.
#'
#' @keywords internal
#' @noRd
emit_progress_notice <- function(text, show_progress = TRUE) {
  if (isTRUE(show_progress)) {
    message(text)
  }
  invisible(NULL)
}

#' Validate Explicit `ncpus` Parameter
#'
#' Validates that `ncpus` is either `NULL` or a single finite integer-valued
#' numeric `>= 1`.
#'
#' @param ncpus Candidate `ncpus` value (`NULL` or positive integer-valued
#'   numeric scalar).
#'
#' @return `NULL` when `ncpus` is `NULL`, otherwise a positive integer scalar.
#'
#' @keywords internal
#' @noRd
validate_ncpus <- function(ncpus) {
  if (is.null(ncpus)) {
    return(NULL)
  }
  if (!is.numeric(ncpus) || length(ncpus) != 1L || !is.finite(ncpus) ||
      ncpus < 1 || ncpus != floor(ncpus)) {
    stop(
      "'ncpus' must be NULL or a single finite positive integer (>= 1).",
      call. = FALSE
    )
  }
  if (ncpus > .Machine$integer.max) {
    return(.Machine$integer.max)
  }
  as.integer(ncpus)
}

#' Parse Parallel Job Count (`-j` / `--jobs`) from a `MAKEFLAGS` String
#'
#' Parses GNU Make `-j` and `--jobs` job specifications from a flags string:
#' `-j4`, `-j 4`, `--jobs=4`, `--jobs 4`, bare `-j`/`--jobs` (returns `Inf`),
#' and sequential `-j1`/`-j 1`/`--jobs=1`/`--jobs 1` (returns `1`). When
#' multiple `-j`/`--jobs` flags appear, the last specification wins.
#'
#' @param flags Character scalar `MAKEFLAGS` value.
#'
#' @return Numeric scalar: `NA_real_` if no job flag is present, `Inf` for bare
#'   unlimited `-j`/`--jobs`, or the parsed positive integer job count.
#'
#' @keywords internal
#' @noRd
parse_makeflags_jobs <- function(flags) {
  if (!is.character(flags) || length(flags) == 0L) {
    return(NA_real_)
  }
  text <- trimws(paste(flags[!is.na(flags)], collapse = " "))
  if (!nzchar(text)) {
    return(NA_real_)
  }

  tokens <- strsplit(text, "[[:space:]]+")[[1L]]
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) == 0L) {
    return(NA_real_)
  }

  jobs <- NA_real_
  i <- 1L
  n <- length(tokens)
  while (i <= n) {
    tok <- tokens[i]
    if (identical(tok, "-j") || identical(tok, "--jobs")) {
      if (i < n && grepl("^[0-9]+$", tokens[i + 1L])) {
        val <- suppressWarnings(as.numeric(tokens[i + 1L]))
        if (is.finite(val) && val >= 1) {
          jobs <- val
        }
        i <- i + 2L
        next
      } else {
        jobs <- Inf
        i <- i + 1L
        next
      }
    } else if (grepl("^-j[0-9]+$", tok)) {
      val <- suppressWarnings(as.numeric(sub("^-j", "", tok)))
      if (is.finite(val) && val >= 1) {
        jobs <- val
      }
    } else if (grepl("^--jobs=[0-9]+$", tok)) {
      val <- suppressWarnings(as.numeric(sub("^--jobs=", "", tok)))
      if (is.finite(val) && val >= 1) {
        jobs <- val
      }
    } else if (identical(tok, "--jobs=")) {
      jobs <- Inf
    }
    i <- i + 1L
  }

  jobs
}

#' Detect Whether Parallel Make Jobs (`-j > 1` or Bare `-j`) Are Configured
#'
#' Inspects `MAKEFLAGS` and the user Makevars file (`R_MAKEVARS_USER` when set
#' and non-empty, otherwise `~/.R/Makevars` if readable, strictly read-only)
#' for parallel job flags so `options(Ncpus = ...)` does not multiply parallel
#' compiler workers.
#'
#' @param makeflags Character scalar `MAKEFLAGS` environment value
#'   (default: `Sys.getenv("MAKEFLAGS", unset = "")`).
#' @param makevars_path Optional character scalar Makevars file path override.
#'   When `NULL`, uses `R_MAKEVARS_USER` if non-empty or `~/.R/Makevars`.
#'
#' @return Logical scalar (`TRUE` if `-j > 1` or bare `-j`/`--jobs` is active).
#'
#' @keywords internal
#' @noRd
has_parallel_makeflags <- function(makeflags = Sys.getenv("MAKEFLAGS", unset = ""),
                                   makevars_path = NULL) {
  env_jobs <- parse_makeflags_jobs(makeflags)
  if (!is.na(env_jobs) && env_jobs > 1) {
    return(TRUE)
  }

  if (is.null(makevars_path)) {
    r_makevars <- Sys.getenv("R_MAKEVARS_USER", unset = "")
    if (nzchar(r_makevars)) {
      makevars_path <- path.expand(r_makevars)
    } else {
      makevars_path <- path.expand("~/.R/Makevars")
    }
  }

  if (!is.character(makevars_path) || length(makevars_path) != 1L ||
      is.na(makevars_path) || !nzchar(makevars_path) ||
      !file.exists(makevars_path) || dir.exists(makevars_path)) {
    return(FALSE)
  }

  lines <- tryCatch(
    readLines(makevars_path, warn = FALSE),
    error = function(e) character()
  )
  if (length(lines) == 0L) {
    return(FALSE)
  }

  # Strip '#' comments and inspect MAKEFLAGS assignments
  cleaned <- trimws(sub("#.*$", "", lines))
  cleaned <- cleaned[nzchar(cleaned)]
  if (length(cleaned) == 0L) {
    return(FALSE)
  }

  pattern <- "^(export[[:space:]]+)?MAKEFLAGS[[:space:]]*([:+?]?=)[[:space:]]*(.*)$"
  accum <- ""
  matched_any <- FALSE
  for (line in cleaned) {
    if (!grepl(pattern, line)) {
      next
    }
    op <- sub(pattern, "\\2", line)
    rhs <- trimws(sub(pattern, "\\3", line))
    if (grepl('^".*"$', rhs) || grepl("^'.*'$", rhs)) {
      rhs <- trimws(substr(rhs, 2L, nchar(rhs) - 1L))
    }
    if (identical(op, "+=")) {
      accum <- trimws(paste(accum, rhs))
      matched_any <- TRUE
    } else if (identical(op, "?=")) {
      if (!nzchar(trimws(makeflags)) && !matched_any) {
        accum <- rhs
        matched_any <- TRUE
      }
    } else {
      accum <- rhs
      matched_any <- TRUE
    }
  }

  if (!matched_any) {
    return(FALSE)
  }

  mv_jobs <- parse_makeflags_jobs(accum)
  !is.na(mv_jobs) && mv_jobs > 1
}

#' Detect Linux Cgroup CPU Quota Limit
#'
#' Inspects cgroup v2 (`/sys/fs/cgroup/cpu.max`) and falls back to cgroup v1
#' (`/sys/fs/cgroup/cpu/cpu.cfs_quota_us` and `cpu.cfs_period_us`). Returns
#' `NA_integer_` if no finite quota is set.
#'
#' @param cgroup_v2_path Character scalar path to cgroup v2 `cpu.max`.
#' @param cgroup_v1_quota_path Character scalar path to cgroup v1 quota file.
#' @param cgroup_v1_period_path Character scalar path to cgroup v1 period file.
#'
#' @return Positive integer scalar core limit (`>= 1L`), or `NA_integer_`.
#'
#' @keywords internal
#' @noRd
detect_cgroup_cpu_limit <- function(cgroup_v2_path = "/sys/fs/cgroup/cpu.max",
                                    cgroup_v1_quota_path = "/sys/fs/cgroup/cpu/cpu.cfs_quota_us",
                                    cgroup_v1_period_path = "/sys/fs/cgroup/cpu/cpu.cfs_period_us") {
  read_first_line <- function(p) {
    if (!is.character(p) || length(p) != 1L || is.na(p) || !nzchar(p) || !file.exists(p)) {
      return(NA_character_)
    }
    lines <- tryCatch(readLines(p, n = 1L, warn = FALSE), error = function(e) character())
    if (length(lines) == 0L) return(NA_character_)
    val <- trimws(lines[1L])
    if (!nzchar(val)) NA_character_ else val
  }

  v2_line <- read_first_line(cgroup_v2_path)
  if (!is.na(v2_line)) {
    parts <- strsplit(v2_line, "[[:space:]]+")[[1L]]
    if (length(parts) >= 2L && !identical(parts[1L], "max")) {
      quota <- suppressWarnings(as.numeric(parts[1L]))
      period <- suppressWarnings(as.numeric(parts[2L]))
      if (is.finite(quota) && is.finite(period) && quota > 0 && period > 0) {
        return(max(1L, as.integer(floor(quota / period))))
      }
    }
  }

  v1_quota_str <- read_first_line(cgroup_v1_quota_path)
  v1_period_str <- read_first_line(cgroup_v1_period_path)
  if (!is.na(v1_quota_str) && !is.na(v1_period_str)) {
    quota <- suppressWarnings(as.numeric(v1_quota_str))
    period <- suppressWarnings(as.numeric(v1_period_str))
    if (is.finite(quota) && is.finite(period) && quota > 0 && period > 0) {
      return(max(1L, as.integer(floor(quota / period))))
    }
  }

  NA_integer_
}

#' Detect Effective Available CPU Cores Bounded by Linux Cgroup Quotas
#'
#' Queries `parallel::detectCores(logical = FALSE)` with fallback to
#' `logical = TRUE`, defaulting safely to `1L` if unavailable. On Linux, bounds
#' the count by any finite cgroup v2 or v1 CPU quota.
#'
#' @param sysname Character scalar operating system name.
#' @param detect_cores_fn Function matching `parallel::detectCores`.
#'
#' @return Positive integer scalar (`>= 1L`).
#'
#' @keywords internal
#' @noRd
detect_effective_cores <- function(sysname = Sys.info()[["sysname"]],
                                   detect_cores_fn = parallel::detectCores) {
  cores <- tryCatch(
    suppressWarnings(as.integer(detect_cores_fn(logical = FALSE))),
    error = function(e) NA_integer_
  )
  if (length(cores) != 1L || is.na(cores) || cores < 1L) {
    cores <- tryCatch(
      suppressWarnings(as.integer(detect_cores_fn(logical = TRUE))),
      error = function(e) NA_integer_
    )
  }
  if (length(cores) != 1L || is.na(cores) || cores < 1L) {
    cores <- 1L
  }

  if (identical(sysname, "Linux")) {
    cg_limit <- tryCatch(
      as.integer(detect_cgroup_cpu_limit()),
      error = function(e) NA_integer_
    )
    if (length(cg_limit) == 1L && !is.na(cg_limit) && cg_limit >= 1L) {
      cores <- min(cores, cg_limit)
    }
  }

  as.integer(max(1L, cores))
}

#' Detect Linux Cgroup Memory Limit in GiB
#'
#' Inspects cgroup v2 (`/sys/fs/cgroup/memory.max`) and falls back to cgroup v1
#' (`/sys/fs/cgroup/memory/memory.limit_in_bytes`). Returns `NA_real_` if no
#' finite limit is set.
#'
#' @param cgroup_v2_path Character scalar path to cgroup v2 `memory.max`.
#' @param cgroup_v1_path Character scalar path to cgroup v1 `memory.limit_in_bytes`.
#'
#' @return Numeric scalar GiB or `NA_real_`.
#'
#' @keywords internal
#' @noRd
detect_cgroup_mem_gb <- function(cgroup_v2_path = "/sys/fs/cgroup/memory.max",
                                 cgroup_v1_path = "/sys/fs/cgroup/memory/memory.limit_in_bytes") {
  read_first_line <- function(p) {
    if (!is.character(p) || length(p) != 1L || is.na(p) || !nzchar(p) || !file.exists(p)) {
      return(NA_character_)
    }
    lines <- tryCatch(readLines(p, n = 1L, warn = FALSE), error = function(e) character())
    if (length(lines) == 0L) return(NA_character_)
    val <- trimws(lines[1L])
    if (!nzchar(val)) NA_character_ else val
  }

  v2_str <- read_first_line(cgroup_v2_path)
  if (!is.na(v2_str) && !identical(v2_str, "max")) {
    bytes <- suppressWarnings(as.numeric(v2_str))
    if (is.finite(bytes) && bytes > 0 && bytes < 2^60) {
      return(bytes / (1024^3))
    }
  }

  v1_str <- read_first_line(cgroup_v1_path)
  if (!is.na(v1_str)) {
    bytes <- suppressWarnings(as.numeric(v1_str))
    if (is.finite(bytes) && bytes > 0 && bytes < 2^60) {
      return(bytes / (1024^3))
    }
  }

  NA_real_
}

#' Detect Available System Memory in GiB
#'
#' On Linux, reads `MemTotal` from `/proc/meminfo` bounded by any finite cgroup
#' v2/v1 memory limit. On macOS (`Darwin`), queries `sysctl -n hw.memsize` via
#' `run_cmd()`. Returns `NA_real_` if memory cannot be determined.
#'
#' @param sysname Character scalar operating system name.
#' @param meminfo_path Character scalar path to `/proc/meminfo`.
#' @param runner Optional subprocess runner forwarded to `run_cmd()`.
#'
#' @return Numeric scalar GiB or `NA_real_`.
#'
#' @keywords internal
#' @noRd
detect_available_mem_gb <- function(sysname = Sys.info()[["sysname"]],
                                    meminfo_path = "/proc/meminfo",
                                    runner = NULL) {
  if (identical(sysname, "Linux")) {
    mem_gb <- NA_real_
    if (is.character(meminfo_path) && length(meminfo_path) == 1L &&
        !is.na(meminfo_path) && nzchar(meminfo_path) && file.exists(meminfo_path)) {
      lines <- tryCatch(readLines(meminfo_path, warn = FALSE), error = function(e) character())
      m <- grep("^MemTotal:[[:space:]]*[0-9]+", lines, value = TRUE)
      if (length(m) > 0L) {
        kb_str <- sub("^MemTotal:[[:space:]]*([0-9]+).*$", "\\1", m[1L])
        kb <- suppressWarnings(as.numeric(kb_str))
        if (is.finite(kb) && kb > 0) {
          mem_gb <- kb / (1024 * 1024)
        }
      }
    }

    cg_gb <- tryCatch(as.numeric(detect_cgroup_mem_gb()), error = function(e) NA_real_)
    if (length(cg_gb) == 1L && is.finite(cg_gb) && cg_gb > 0) {
      mem_gb <- if (is.finite(mem_gb) && mem_gb > 0) min(mem_gb, cg_gb) else cg_gb
    }

    if (is.finite(mem_gb) && mem_gb > 0) {
      return(mem_gb)
    }
    return(NA_real_)
  }

  if (identical(sysname, "Darwin")) {
    res <- run_cmd("sysctl", c("-n", "hw.memsize"), runner = runner)
    if (isTRUE(res$ok) && length(res$output) > 0L) {
      non_empty <- trimws(res$output)
      non_empty <- non_empty[nzchar(non_empty)]
      if (length(non_empty) > 0L) {
        bytes <- suppressWarnings(as.numeric(non_empty[1L]))
        if (is.finite(bytes) && bytes > 0) {
          return(bytes / (1024^3))
        }
      }
    }
    return(NA_real_)
  }

  NA_real_
}

#' Resolve Safe `Ncpus` Value for R Package Installation
#'
#' Applies deterministic CPU, Linux cgroup, RAM, `MAKEFLAGS`/Makevars `-j`, and
#' global ceiling (`4L`) safety bounds for `options(Ncpus = ...)`:
#' `max(1L, min(cpu_cap, mem_cap, 4L))`, where `cpu_cap` reserves 1 core of
#' headroom (`max(1L, effective_cores - 1L)`) and `mem_cap` reserves 2 GiB for
#' the OS/IDE plus 2 GiB per worker (`max(1L, floor((mem_gb - 2) / 2))`). When
#' `ncpus = NULL`, preserves any valid pre-configured `getOption("Ncpus")`.
#'
#' @param ncpus Optional positive integer scalar override (`NULL` for automatic
#'   resolution; `1L` for unconditional sequential troubleshooting mode).
#' @param sysname Character scalar operating system name
#'   (default: `Sys.info()[["sysname"]]`).
#'
#' @return Positive integer scalar `Ncpus` value (`>= 1L`).
#'
#' @keywords internal
#' @noRd
resolve_ncpus <- function(ncpus = NULL, sysname = Sys.info()[["sysname"]]) {
  req_ncpus <- validate_ncpus(ncpus)

  if (!is.null(req_ncpus) && identical(req_ncpus, 1L)) {
    return(1L)
  }

  if (is.null(req_ncpus)) {
    opt <- getOption("Ncpus")
    if (!is.null(opt) && is.numeric(opt) && length(opt) == 1L &&
        is.finite(opt) && opt >= 1 && opt == floor(opt)) {
      if (opt > .Machine$integer.max) {
        return(.Machine$integer.max)
      }
      return(as.integer(opt))
    }
  }

  parallel_mf <- isTRUE(has_parallel_makeflags())
  if (parallel_mf) {
    if (!is.null(req_ncpus)) {
      message(
        sprintf(
          paste0(
            "Parallel MAKEFLAGS/Makevars (-j) detected; capping requested ncpus = %d to 1 ",
            "to avoid nested parallel compilation."
          ),
          req_ncpus
        )
      )
    }
    return(1L)
  }

  effective_cores <- detect_effective_cores(sysname = sysname)
  if (length(effective_cores) != 1L || is.na(effective_cores) || effective_cores < 1L) {
    effective_cores <- 1L
  }
  cpu_cap <- max(1L, as.integer(effective_cores) - 1L)

  mem_gb <- detect_available_mem_gb(sysname = sysname)
  mem_cap <- if (length(mem_gb) != 1L || is.na(mem_gb) || !is.finite(mem_gb) || mem_gb <= 0) {
    1L
  } else {
    max(1L, as.integer(floor((mem_gb - 2) / 2)))
  }

  hardware_cap <- max(1L, min(cpu_cap, mem_cap, 4L))

  if (!is.null(req_ncpus)) {
    if (req_ncpus > hardware_cap) {
      message(
        sprintf(
          "Requested ncpus = %d exceeds safe hardware limit (%d); capping Ncpus to %d.",
          req_ncpus,
          hardware_cap,
          hardware_cap
        )
      )
      return(as.integer(hardware_cap))
    }
    return(as.integer(req_ncpus))
  }

  as.integer(hardware_cap)
}
