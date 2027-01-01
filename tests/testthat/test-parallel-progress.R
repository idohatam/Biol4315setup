capture_messages <- function(expr) {
  msgs <- character()
  value <- withCallingHandlers(
    expr,
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(value = value, messages = msgs)
}

# ==============================================================================
# D8: validate_ncpus(), hardware/cgroup detection, MAKEFLAGS, resolve_ncpus()
# ==============================================================================

test_that("validate_ncpus handles NULL, positive integers, clamping, and invalid inputs", {
  expect_null(validate_ncpus(NULL))
  expect_identical(validate_ncpus(1), 1L)
  expect_identical(validate_ncpus(1L), 1L)
  expect_identical(validate_ncpus(4), 4L)
  expect_identical(validate_ncpus(4L), 4L)

  expect_identical(
    validate_ncpus(as.numeric(.Machine$integer.max) + 100),
    .Machine$integer.max
  )

  invalid_inputs <- list(
    0, -1, -5L, 1.5, NA, NA_integer_, NA_real_, NaN, Inf, -Inf,
    "2", c(1, 2), TRUE, numeric(0)
  )
  for (bad in invalid_inputs) {
    expect_error(
      validate_ncpus(bad),
      "'ncpus' must be NULL or a single finite positive integer",
      fixed = TRUE
    )
  }
})

test_that("resolve_ncpus auto mode applies max(1L, min(cpu_cap, mem_cap, 4L)) bounds", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars")
  )
  withr::local_options(list(Ncpus = NULL))

  cases <- list(
    list(label = "4 GB RAM / 8 cores -> 1L", cores = 8L, mem = 4, expected = 1L),
    list(label = "6 GB RAM / 8 cores -> 2L", cores = 8L, mem = 6, expected = 2L),
    list(label = "8 GB RAM / 8 cores -> 3L", cores = 8L, mem = 8, expected = 3L),
    list(label = "8 GB RAM / 2 cores -> 1L", cores = 2L, mem = 8, expected = 1L),
    list(label = "8 GB RAM / 1 core -> 1L", cores = 1L, mem = 8, expected = 1L),
    list(label = "32 GB RAM / 16 cores -> 4L ceiling", cores = 16L, mem = 32, expected = 4L),
    list(label = "NA RAM / 8 cores -> 1L fallback", cores = 8L, mem = NA_real_, expected = 1L),
    list(label = "0 GB RAM / 8 cores -> 1L fallback", cores = 8L, mem = 0, expected = 1L),
    list(label = "NA cores / 16 GB RAM -> 1L fallback", cores = NA_integer_, mem = 16, expected = 1L)
  )

  for (tc in cases) {
    local_mocked_bindings(
      detect_effective_cores = function(...) tc$cores,
      detect_available_mem_gb = function(...) tc$mem
    )
    expect_identical(
      resolve_ncpus(ncpus = NULL, sysname = "Linux"),
      tc$expected,
      info = tc$label
    )
  }
})

test_that("detect_effective_cores handles physical/logical fallbacks, errors, and Linux cgroup bounds", {
  # Physical cores returned directly on Darwin (cgroup limit not consulted)
  local_mocked_bindings(detect_cgroup_cpu_limit = function(...) 1L)
  expect_identical(
    detect_effective_cores(
      sysname = "Darwin",
      detect_cores_fn = function(logical = TRUE) if (isFALSE(logical)) 8L else 16L
    ),
    8L
  )

  # logical = FALSE returns NA -> falls back to logical = TRUE
  expect_identical(
    detect_effective_cores(
      sysname = "Darwin",
      detect_cores_fn = function(logical = TRUE) if (isFALSE(logical)) NA_integer_ else 4L
    ),
    4L
  )

  # logical = FALSE errors -> falls back to logical = TRUE
  expect_identical(
    detect_effective_cores(
      sysname = "Darwin",
      detect_cores_fn = function(logical = TRUE) {
        if (isFALSE(logical)) stop("physical core probe failed")
        6L
      }
    ),
    6L
  )

  # Both NA, 0, non-finite, or error -> safely falls back to 1L
  expect_identical(
    detect_effective_cores(sysname = "Darwin", detect_cores_fn = function(...) NA_integer_),
    1L
  )
  expect_identical(
    detect_effective_cores(sysname = "Darwin", detect_cores_fn = function(...) 0L),
    1L
  )
  expect_identical(
    detect_effective_cores(sysname = "Darwin", detect_cores_fn = function(...) Inf),
    1L
  )
  expect_identical(
    detect_effective_cores(sysname = "Darwin", detect_cores_fn = function(...) stop("boom")),
    1L
  )

  # Linux cgroup CPU quota bounding
  local_mocked_bindings(detect_cgroup_cpu_limit = function(...) 2L)
  expect_identical(
    detect_effective_cores(sysname = "Linux", detect_cores_fn = function(...) 8L),
    2L
  )
  expect_identical(
    detect_effective_cores(sysname = "Linux", detect_cores_fn = function(...) 1L),
    1L
  )

  local_mocked_bindings(detect_cgroup_cpu_limit = function(...) NA_integer_)
  expect_identical(
    detect_effective_cores(sysname = "Linux", detect_cores_fn = function(...) 8L),
    8L
  )

  local_mocked_bindings(detect_cgroup_cpu_limit = function(...) stop("unreadable cgroup"))
  expect_identical(
    detect_effective_cores(sysname = "Linux", detect_cores_fn = function(...) 8L),
    8L
  )
})

test_that("detect_cgroup_cpu_limit parses cgroup v2 and v1 quota files and edge cases", {
  tmp <- withr::local_tempdir()
  missing_path <- file.path(tmp, "does-not-exist")

  # cgroup v2 finite quota -> 2L
  v2_two <- file.path(tmp, "v2-cpu.max")
  writeLines("200000 100000", v2_two)
  expect_identical(
    detect_cgroup_cpu_limit(v2_two, missing_path, missing_path),
    2L
  )

  # cgroup v2 fractional quota (< 1 core) -> clamped to 1L
  v2_frac <- file.path(tmp, "v2-frac.max")
  writeLines("50000 100000", v2_frac)
  expect_identical(
    detect_cgroup_cpu_limit(v2_frac, missing_path, missing_path),
    1L
  )

  # cgroup v2 "max 100000" -> falls back to v1 if present, else NA_integer_
  v2_max <- file.path(tmp, "v2-max.max")
  writeLines("max 100000", v2_max)
  expect_identical(
    detect_cgroup_cpu_limit(v2_max, missing_path, missing_path),
    NA_integer_
  )

  v1_quota <- file.path(tmp, "v1-quota")
  v1_period <- file.path(tmp, "v1-period")
  writeLines("300000", v1_quota)
  writeLines("100000", v1_period)
  expect_identical(
    detect_cgroup_cpu_limit(v2_max, v1_quota, v1_period),
    3L
  )

  # cgroup v1 directly (v2 missing) -> 3L
  expect_identical(
    detect_cgroup_cpu_limit(missing_path, v1_quota, v1_period),
    3L
  )

  # cgroup v1 fractional -> 1L
  v1_frac <- file.path(tmp, "v1-frac-quota")
  writeLines("50000", v1_frac)
  expect_identical(
    detect_cgroup_cpu_limit(missing_path, v1_frac, v1_period),
    1L
  )

  # cgroup v1 unlimited (-1) -> NA_integer_
  v1_unlim <- file.path(tmp, "v1-unlim-quota")
  writeLines("-1", v1_unlim)
  expect_identical(
    detect_cgroup_cpu_limit(missing_path, v1_unlim, v1_period),
    NA_integer_
  )

  # Missing files -> NA_integer_
  expect_identical(
    detect_cgroup_cpu_limit(missing_path, missing_path, missing_path),
    NA_integer_
  )
})

test_that("detect_cgroup_mem_gb parses cgroup v2 and v1 memory limits and ignores sentinels", {
  tmp <- withr::local_tempdir()
  missing_path <- file.path(tmp, "does-not-exist")

  # cgroup v2 finite bytes -> GiB
  v2_mem <- file.path(tmp, "v2-mem.max")
  writeLines(format(4 * 1024^3, scientific = FALSE), v2_mem)
  expect_equal(detect_cgroup_mem_gb(v2_mem, missing_path), 4)

  # cgroup v2 "max" -> falls back to v1 or NA_real_
  v2_max <- file.path(tmp, "v2-mem-max")
  writeLines("max", v2_max)
  expect_identical(detect_cgroup_mem_gb(v2_max, missing_path), NA_real_)

  v1_mem <- file.path(tmp, "v1-mem-limit")
  writeLines(format(6 * 1024^3, scientific = FALSE), v1_mem)
  expect_equal(detect_cgroup_mem_gb(v2_max, v1_mem), 6)

  # cgroup v2 huge sentinel (>= 2^60) -> ignored, falls back to v1 or NA_real_
  v2_huge <- file.path(tmp, "v2-mem-huge")
  writeLines("9223372036854771712", v2_huge)
  expect_equal(detect_cgroup_mem_gb(v2_huge, v1_mem), 6)
  expect_identical(detect_cgroup_mem_gb(v2_huge, missing_path), NA_real_)

  # cgroup v1 finite bytes and huge sentinel
  expect_equal(detect_cgroup_mem_gb(missing_path, v1_mem), 6)

  v1_huge <- file.path(tmp, "v1-mem-huge")
  writeLines("9223372036854771712", v1_huge)
  expect_identical(detect_cgroup_mem_gb(missing_path, v1_huge), NA_real_)

  # Missing files -> NA_real_
  expect_identical(detect_cgroup_mem_gb(missing_path, missing_path), NA_real_)
})

test_that("detect_available_mem_gb handles Linux /proc/meminfo, cgroup cap, Darwin sysctl, and unsupported OS", {
  tmp <- withr::local_tempdir()
  meminfo_16g <- file.path(tmp, "meminfo")
  writeLines(
    c(
      "MemTotal:       16777216 kB",
      "MemFree:         4194304 kB"
    ),
    meminfo_16g
  )
  missing_meminfo <- file.path(tmp, "missing-meminfo")

  # Linux /proc/meminfo without cgroup limit -> 16 GiB
  local_mocked_bindings(detect_cgroup_mem_gb = function(...) NA_real_)
  expect_equal(
    detect_available_mem_gb(sysname = "Linux", meminfo_path = meminfo_16g),
    16
  )

  # Linux cgroup limit lower than MemTotal -> capped to cgroup limit (6 GiB)
  local_mocked_bindings(detect_cgroup_mem_gb = function(...) 6)
  expect_equal(
    detect_available_mem_gb(sysname = "Linux", meminfo_path = meminfo_16g),
    6
  )

  # Linux cgroup limit higher than MemTotal -> keeps MemTotal (16 GiB)
  local_mocked_bindings(detect_cgroup_mem_gb = function(...) 32)
  expect_equal(
    detect_available_mem_gb(sysname = "Linux", meminfo_path = meminfo_16g),
    16
  )

  # Linux missing /proc/meminfo falls back to cgroup limit if available, else NA_real_
  local_mocked_bindings(detect_cgroup_mem_gb = function(...) 4)
  expect_equal(
    detect_available_mem_gb(sysname = "Linux", meminfo_path = missing_meminfo),
    4
  )
  local_mocked_bindings(detect_cgroup_mem_gb = function(...) NA_real_)
  expect_identical(
    detect_available_mem_gb(sysname = "Linux", meminfo_path = missing_meminfo),
    NA_real_
  )

  # Darwin sysctl -n hw.memsize via mocked runner
  captured_cmd <- NULL
  expect_equal(
    detect_available_mem_gb(
      sysname = "Darwin",
      runner = function(command, args, env) {
        captured_cmd <<- list(command = command, args = args)
        list(status = 0L, output = "17179869184")
      }
    ),
    16
  )
  expect_identical(captured_cmd$command, "sysctl")
  expect_identical(captured_cmd$args, c("-n", "hw.memsize"))

  expect_identical(
    detect_available_mem_gb(
      sysname = "Darwin",
      runner = function(command, args, env) list(status = 1L, output = "error")
    ),
    NA_real_
  )
  expect_identical(
    detect_available_mem_gb(
      sysname = "Darwin",
      runner = function(command, args, env) list(status = 0L, output = "not-a-number")
    ),
    NA_real_
  )
  expect_identical(
    detect_available_mem_gb(
      sysname = "Darwin",
      runner = function(command, args, env) list(status = 0L, output = character())
    ),
    NA_real_
  )

  # Unsupported OS -> NA_real_
  expect_identical(detect_available_mem_gb(sysname = "Windows"), NA_real_)
  expect_identical(detect_available_mem_gb(sysname = "FreeBSD"), NA_real_)
})

test_that("resolve_ncpus preserves getOption('Ncpus'), honors ncpus = 1L, and clamps explicit values", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars")
  )
  local_mocked_bindings(
    detect_effective_cores = function(...) 8L,
    detect_available_mem_gb = function(...) 16
  )

  # Preserves valid getOption("Ncpus") when ncpus = NULL (even above auto cap 4L)
  withr::local_options(list(Ncpus = 2L))
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 2L)

  withr::local_options(list(Ncpus = 6L))
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 6L)

  withr::local_options(list(Ncpus = as.numeric(.Machine$integer.max) + 10))
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), .Machine$integer.max)

  # Ignores invalid getOption("Ncpus") and falls back to auto hardware cap (4L)
  for (bad_opt in list("bad", 0, -2, 1.5, NA_integer_, Inf, c(2, 4))) {
    withr::local_options(list(Ncpus = bad_opt))
    expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 4L)
  }

  # Explicit ncpus = 1L ALWAYS returns 1L without any capping message
  withr::local_options(list(Ncpus = 4L))
  withr::local_envvar(MAKEFLAGS = "-j4")
  res_one <- capture_messages(resolve_ncpus(ncpus = 1L, sysname = "Linux"))
  expect_identical(res_one$value, 1L)
  expect_length(res_one$messages, 0L)

  # Explicit ncpus > 1L within hardware cap -> returns requested silently
  withr::local_envvar(MAKEFLAGS = "")
  withr::local_options(list(Ncpus = NULL))
  res_within <- capture_messages(resolve_ncpus(ncpus = 2L, sysname = "Linux"))
  expect_identical(res_within$value, 2L)
  expect_length(res_within$messages, 0L)

  # Explicit ncpus > 1L exceeding hardware cap -> clamped with explanatory message
  res_capped <- capture_messages(resolve_ncpus(ncpus = 8L, sysname = "Linux"))
  expect_identical(res_capped$value, 4L)
  expect_true(any(grepl("Requested ncpus = 8 exceeds safe hardware limit \\(4\\); capping Ncpus to 4\\.", res_capped$messages)))

  # Hardware cap driven by RAM (6 GB -> mem_cap = 2L)
  local_mocked_bindings(detect_available_mem_gb = function(...) 6)
  res_ram_cap <- capture_messages(resolve_ncpus(ncpus = 3L, sysname = "Linux"))
  expect_identical(res_ram_cap$value, 2L)
  expect_true(any(grepl("Requested ncpus = 3 exceeds safe hardware limit \\(2\\); capping Ncpus to 2\\.", res_ram_cap$messages)))
})

test_that("parse_makeflags_jobs and has_parallel_makeflags handle GNU Make flags and Makevars", {
  # parse_makeflags_jobs() flag forms & last-flag-wins semantics
  expect_identical(parse_makeflags_jobs(""), NA_real_)
  expect_identical(parse_makeflags_jobs(NA_character_), NA_real_)
  expect_identical(parse_makeflags_jobs(character()), NA_real_)
  expect_identical(parse_makeflags_jobs("-O2 -Wall"), NA_real_)
  expect_identical(parse_makeflags_jobs("-j4"), 4)
  expect_identical(parse_makeflags_jobs("-j 4"), 4)
  expect_identical(parse_makeflags_jobs("--jobs=4"), 4)
  expect_identical(parse_makeflags_jobs("--jobs 4"), 4)
  expect_identical(parse_makeflags_jobs("-j"), Inf)
  expect_identical(parse_makeflags_jobs("--jobs"), Inf)
  expect_identical(parse_makeflags_jobs("--jobs="), Inf)
  expect_identical(parse_makeflags_jobs("-j -O2"), Inf)
  expect_identical(parse_makeflags_jobs("-j1"), 1)
  expect_identical(parse_makeflags_jobs("-j 1"), 1)
  expect_identical(parse_makeflags_jobs("--jobs=1"), 1)
  expect_identical(parse_makeflags_jobs("--jobs 1"), 1)
  expect_identical(parse_makeflags_jobs("-j4 -j1"), 1)
  expect_identical(parse_makeflags_jobs("-j1 -j4"), 4)
  expect_identical(parse_makeflags_jobs("--jobs=8 -j 2"), 2)
  expect_identical(parse_makeflags_jobs("-j -j1"), 1)
  expect_identical(parse_makeflags_jobs("-j1 -j"), Inf)

  tmp <- withr::local_tempdir()
  no_mv <- file.path(tmp, "nonexistent-makevars")

  # Env MAKEFLAGS detection
  for (par_flag in c("-j4", "-j 4", "--jobs=4", "--jobs 4", "-j", "--jobs", "--jobs=", "-j1 -j4")) {
    expect_true(has_parallel_makeflags(makeflags = par_flag, makevars_path = no_mv), info = par_flag)
  }
  for (seq_flag in c("", "-O2", "-j1", "-j 1", "--jobs=1", "--jobs 1", "-j4 -j1")) {
    expect_false(has_parallel_makeflags(makeflags = seq_flag, makevars_path = no_mv), info = seq_flag)
  }

  # Directory or missing Makevars returns FALSE safely
  expect_false(has_parallel_makeflags(makeflags = "", makevars_path = tmp))
  expect_false(has_parallel_makeflags(makeflags = "", makevars_path = no_mv))

  # Makevars comments, operators (=, :=, +=, ?=), export, and quotes via R_MAKEVARS_USER
  write_mv <- function(lines, name) {
    p <- file.path(tmp, name)
    writeLines(lines, p)
    p
  }

  mv_comment <- write_mv(c("# MAKEFLAGS = -j4", "PKG_CXXFLAGS = -O2"), "mv-comment")
  expect_false(has_parallel_makeflags(makeflags = "", makevars_path = mv_comment))

  mv_inline_comment <- write_mv("MAKEFLAGS = -j4 # parallel build", "mv-inline")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_inline_comment))

  mv_colon <- write_mv("MAKEFLAGS := --jobs=4", "mv-colon")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_colon))

  mv_plus_par <- write_mv(c("MAKEFLAGS = -O2", "MAKEFLAGS += -j 4"), "mv-plus-par")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_plus_par))

  mv_plus_seq <- write_mv(c("MAKEFLAGS = -j4", "MAKEFLAGS += -j1"), "mv-plus-seq")
  expect_false(has_parallel_makeflags(makeflags = "", makevars_path = mv_plus_seq))

  mv_qeq <- write_mv("MAKEFLAGS ?= -j4", "mv-qeq")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_qeq))
  expect_false(has_parallel_makeflags(makeflags = "-O2", makevars_path = mv_qeq))
  expect_false(has_parallel_makeflags(makeflags = "-j1", makevars_path = mv_qeq))

  mv_qeq_after <- write_mv(c("MAKEFLAGS = -j1", "MAKEFLAGS ?= -j4"), "mv-qeq-after")
  expect_false(has_parallel_makeflags(makeflags = "", makevars_path = mv_qeq_after))

  mv_export <- write_mv("export MAKEFLAGS = -j4", "mv-export")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_export))

  mv_dquote <- write_mv('MAKEFLAGS = "-j4"', "mv-dquote")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_dquote))

  mv_squote <- write_mv("MAKEFLAGS = '-j 4'", "mv-squote")
  expect_true(has_parallel_makeflags(makeflags = "", makevars_path = mv_squote))

  # Integration with resolve_ncpus() via env MAKEFLAGS and R_MAKEVARS_USER
  local_mocked_bindings(
    detect_effective_cores = function(...) 8L,
    detect_available_mem_gb = function(...) 16
  )
  withr::local_options(list(Ncpus = NULL))

  # Auto mode caps silently to 1L on parallel MAKEFLAGS or bare -j
  withr::local_envvar(MAKEFLAGS = "-j4", R_MAKEVARS_USER = no_mv)
  auto_mf <- capture_messages(resolve_ncpus(ncpus = NULL, sysname = "Linux"))
  expect_identical(auto_mf$value, 1L)
  expect_length(auto_mf$messages, 0L)

  withr::local_envvar(MAKEFLAGS = "-j", R_MAKEVARS_USER = no_mv)
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 1L)

  # Explicit ncpus > 1L caps to 1L with explanatory message
  explicit_mf <- capture_messages(resolve_ncpus(ncpus = 3L, sysname = "Linux"))
  expect_identical(explicit_mf$value, 1L)
  expect_true(any(grepl("Parallel MAKEFLAGS/Makevars \\(-j\\) detected; capping requested ncpus = 3 to 1", explicit_mf$messages)))

  # R_MAKEVARS_USER with MAKEFLAGS = -j4 also caps explicit ncpus > 1L with message
  withr::local_envvar(MAKEFLAGS = "", R_MAKEVARS_USER = mv_export)
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 1L)
  explicit_mv <- capture_messages(resolve_ncpus(ncpus = 2L, sysname = "Linux"))
  expect_identical(explicit_mv$value, 1L)
  expect_true(any(grepl("capping requested ncpus = 2 to 1", explicit_mv$messages)))

  # Sequential MAKEFLAGS = -j1 does NOT cap auto or explicit ncpus
  withr::local_envvar(MAKEFLAGS = "-j1", R_MAKEVARS_USER = no_mv)
  expect_identical(resolve_ncpus(ncpus = NULL, sysname = "Linux"), 4L)
  seq_explicit <- capture_messages(resolve_ncpus(ncpus = 3L, sysname = "Linux"))
  expect_identical(seq_explicit$value, 3L)
  expect_length(seq_explicit$messages, 0L)
})

# ==============================================================================
# D8: options(Ncpus) restoration, P3M probe skipping, partial resume, build=FALSE
# ==============================================================================

test_that("package_setup sets and restores options(Ncpus) on normal completion and error paths", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  local_mocked_bindings(
    detect_effective_cores = function(...) 8L,
    detect_available_mem_gb = function(...) 8
  )

  pkgs <- course_r_packages()

  # 1. Originally NULL -> resolved to 3L during install, restored to NULL on exit
  withr::local_options(list(Ncpus = NULL))
  installed_state <- c(pkgs$cran[-1L], pkgs$bioconductor[-1L], pkgs$github_pkg)
  seen_cran_ncpus <- NULL
  seen_bioc_ncpus <- NULL

  res_norm <- suppressMessages(
    package_setup(
      installed_fn = function() installed_state,
      cran_install_fn = function(p) {
        seen_cran_ncpus <<- getOption("Ncpus")
        installed_state <<- union(installed_state, p)
      },
      bioc_install_fn = function(p) {
        seen_bioc_ncpus <<- getOption("Ncpus")
        installed_state <<- union(installed_state, p)
      },
      github_install_fn = function(url) stop("should not run"),
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE,
      ncpus = NULL
    )
  )
  expect_true(res_norm$ok)
  expect_identical(seen_cran_ncpus, 3L)
  expect_identical(seen_bioc_ncpus, 3L)
  expect_null(getOption("Ncpus"))

  # 2. Originally 2L -> preserved on ncpus = NULL, overridden to 1L on ncpus = 1L, restored to 2L
  withr::local_options(list(Ncpus = 2L))
  installed_state2a <- c(pkgs$cran[-1L], pkgs$bioconductor, pkgs$github_pkg)
  seen_preserved <- NULL
  suppressMessages(
    package_setup(
      installed_fn = function() installed_state2a,
      cran_install_fn = function(p) {
        seen_preserved <<- getOption("Ncpus")
        installed_state2a <<- union(installed_state2a, p)
      },
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE,
      ncpus = NULL
    )
  )
  expect_identical(seen_preserved, 2L)
  expect_identical(getOption("Ncpus"), 2L)

  installed_state2 <- c(pkgs$cran[-1L], pkgs$bioconductor, pkgs$github_pkg)
  seen_one <- NULL
  suppressMessages(
    package_setup(
      installed_fn = function() installed_state2,
      cran_install_fn = function(p) {
        seen_one <<- getOption("Ncpus")
        installed_state2 <<- union(installed_state2, p)
      },
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE,
      ncpus = 1L
    )
  )
  expect_identical(seen_one, 1L)
  expect_identical(getOption("Ncpus"), 2L)

  # 3. Error path restores Ncpus when originally NULL and when originally 2L
  withr::local_options(list(Ncpus = NULL))
  expect_error(
    suppressMessages(
      package_setup(
        installed_fn = function() stop("abrupt error"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE
      )
    ),
    "abrupt error"
  )
  expect_null(getOption("Ncpus"))

  withr::local_options(list(Ncpus = 2L))
  expect_error(
    suppressMessages(
      package_setup(
        installed_fn = function() stop("abrupt error 2"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE,
        ncpus = 1L
      )
    ),
    "abrupt error 2"
  )
  expect_identical(getOption("Ncpus"), 2L)
})

test_that("package_setup skips all P3M HTTP HEAD probes when all course packages are installed", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  withr::local_options(list(
    repos = c(CRAN = "@CRAN@"),
    BioC_mirror = NULL,
    Ncpus = NULL
  ))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  os_release <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), os_release)

  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)
  probe_count <- 0L

  res <- suppressMessages(
    package_setup(
      installed_fn = function() all_pkgs,
      cran_install_fn = function(p) stop("CRAN installer must not run"),
      bioc_install_fn = function(p) stop("Bioconductor installer must not run"),
      github_install_fn = function(url) stop("GitHub installer must not run"),
      sysname = "Linux",
      machine = "x86_64",
      os_release_path = os_release,
      probe_url_fn = function(url, user_agent) {
        probe_count <<- probe_count + 1L
        TRUE
      },
      bioc_version_fn = function() "3.22"
    )
  )

  expect_identical(probe_count, 0L)
  expect_true(res$ok)
  expect_identical(res$status, "already_installed")
  expect_identical(res$already_installed, all_pkgs)
  expect_length(res$installed, 0L)
  expect_length(res$all_failed, 0L)
})

test_that("package_setup supports partial-install resume for GitHub-only and Bioconductor-only gaps", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  withr::local_options(list(
    repos = c(CRAN = "@CRAN@"),
    BioC_mirror = NULL,
    Ncpus = NULL
  ))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  os_release <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), os_release)
  pkgs <- course_r_packages()

  # 1. Only missing_github is non-empty
  state_gh <- c(pkgs$cran, pkgs$bioconductor)
  cran_called <- FALSE
  bioc_called <- FALSE
  gh_url_seen <- NULL

  expect_warning(
    res_gh <- suppressMessages(
      package_setup(
        installed_fn = function() state_gh,
        cran_install_fn = function(p) {
          cran_called <<- TRUE
        },
        bioc_install_fn = function(p) {
          bioc_called <<- TRUE
        },
        github_install_fn = function(url) {
          gh_url_seen <<- url
          state_gh <<- union(state_gh, "compGenomRData")
        },
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_release,
        probe_url_fn = function(url, user_agent) FALSE,
        bioc_version_fn = function() "3.22"
      )
    ),
    "p3m\\.dev.*binary CRAN"
  )

  expect_false(cran_called)
  expect_false(bioc_called)
  expect_identical(gh_url_seen, pkgs$github_url)
  expect_true(res_gh$ok)
  expect_identical(res_gh$status, "installed")
  expect_identical(res_gh$already_installed, c(pkgs$cran, pkgs$bioconductor))
  expect_identical(res_gh$installed, "compGenomRData")
  expect_length(res_gh$all_failed, 0L)

  # 2. Only missing_bioc is non-empty (2 packages)
  missing_two <- pkgs$bioconductor[1:2]
  state_bioc <- c(pkgs$cran, setdiff(pkgs$bioconductor, missing_two), pkgs$github_pkg)
  cran_called2 <- FALSE
  gh_called2 <- FALSE
  bioc_pkgs_seen <- NULL
  bioc_mirror_seen <- NULL

  res_bioc <- suppressMessages(
    package_setup(
      installed_fn = function() state_bioc,
      cran_install_fn = function(p) {
        cran_called2 <<- TRUE
      },
      bioc_install_fn = function(p) {
        bioc_pkgs_seen <<- p
        bioc_mirror_seen <<- getOption("BioC_mirror")
        state_bioc <<- union(state_bioc, p)
      },
      github_install_fn = function(url) {
        gh_called2 <<- TRUE
      },
      sysname = "Linux",
      machine = "x86_64",
      os_release_path = os_release,
      probe_url_fn = function(url, user_agent) TRUE,
      bioc_version_fn = function() "3.22"
    )
  )

  expect_false(cran_called2)
  expect_false(gh_called2)
  expect_identical(bioc_pkgs_seen, missing_two)
  expect_identical(bioc_mirror_seen, "https://p3m.dev/bioconductor/__linux__/noble/latest")
  expect_true(res_bioc$ok)
  expect_identical(res_bioc$status, "installed")
  expect_identical(res_bioc$installed, missing_two)
  expect_length(res_bioc$all_failed, 0L)
})

test_that("package_setup default remotes::install_url path uses pinned CDN URL with build = FALSE and upgrade = 'never'", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  withr::local_options(list(Ncpus = NULL))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  pkgs <- course_r_packages()
  installed_state <- c(pkgs$cran, pkgs$bioconductor)
  gh_args <- NULL

  local_mocked_bindings(
    install_url = function(url, upgrade = "default", build = TRUE, ...) {
      gh_args <<- list(url = url, upgrade = upgrade, build = build)
      installed_state <<- union(installed_state, "compGenomRData")
    },
    install_github = function(...) stop("remotes::install_github must never be called"),
    .package = "remotes"
  )

  res <- suppressMessages(
    package_setup(
      installed_fn = function() installed_state,
      cran_install_fn = function(p) stop("CRAN must not run"),
      bioc_install_fn = function(p) stop("Bioconductor must not run"),
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE
    )
  )

  expect_true(res$ok)
  expect_identical(gh_args$url, pkgs$github_url)
  expect_identical(gh_args$upgrade, "never")
  expect_identical(gh_args$build, FALSE)
})

# ==============================================================================
# D9: Two-tier plain-newline progress UX & show_progress validation/suppression
# ==============================================================================

test_that("validate_show_progress, format_elapsed, and progress emitters behave deterministically", {
  expect_identical(validate_show_progress(TRUE), TRUE)
  expect_identical(validate_show_progress(FALSE), FALSE)

  for (bad in list(NA, c(TRUE, FALSE), logical(0), 1, 0, "TRUE", NULL)) {
    expect_error(
      validate_show_progress(bad),
      "'show_progress' must be a single non-NA logical value",
      fixed = TRUE
    )
  }

  expect_identical(format_elapsed(0), "0.0s")
  expect_identical(format_elapsed(1.234), "1.2s")
  expect_identical(format_elapsed(12.36), "12.4s")
  expect_identical(format_elapsed(-5.2), "0.0s")
  expect_identical(format_elapsed(NA), "0.0s")
  expect_identical(format_elapsed(NA_real_), "0.0s")
  expect_identical(format_elapsed(Inf), "0.0s")
  expect_identical(format_elapsed(-Inf), "0.0s")
  expect_identical(format_elapsed(NaN), "0.0s")
  expect_identical(format_elapsed("not-numeric"), "0.0s")
  expect_identical(format_elapsed(numeric(0)), "0.0s")

  banner_on <- capture_messages(emit_step_banner(2L, 6L, "Checking Conda...", show_progress = TRUE))
  expect_length(banner_on$messages, 1L)
  expect_match(banner_on$messages[1L], "^\\[Step 2/6\\] Checking Conda\\.\\.\\.")

  banner_off <- capture_messages(emit_step_banner(2L, 6L, "Checking Conda...", show_progress = FALSE))
  expect_length(banner_off$messages, 0L)

  notice_on <- capture_messages(emit_progress_notice("All done in 0.1s.", show_progress = TRUE))
  expect_length(notice_on$messages, 1L)
  expect_match(notice_on$messages[1L], "All done in 0\\.1s\\.")

  notice_off <- capture_messages(emit_progress_notice("All done in 0.1s.", show_progress = FALSE))
  expect_length(notice_off$messages, 0L)
})

test_that("conda_whats_installed and package_setup emit ordered plain-newline progress without CR or ANSI", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars")
  )
  withr::local_options(list(Ncpus = NULL))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "mf")
  fake_env_bin <- file.path(fake_prefix, "envs", "biol4315", "bin")
  fake_renviron <- file.path(tmp_dir, "test.Renviron")
  fake_platform <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )

  forwarded <- list()

  local_mocked_bindings(
    assert_supported_os = function(...) invisible(TRUE),
    resolve_platform = function(...) fake_platform,
    run_preflight_checks = function(...) list(ok = TRUE, checks = list(), warnings = character()),
    find_conda_prefix = function(prefix = NULL, ...) {
      list(
        found = TRUE,
        prefix = fake_prefix,
        conda_bin = file.path(fake_prefix, "bin", "conda"),
        mamba_bin = file.path(fake_prefix, "bin", "mamba"),
        source = "explicit_prefix"
      )
    },
    setup_conda_env = function(conda_info, env_name = "biol4315", show_progress = TRUE, ...) {
      forwarded$env_show_progress <<- show_progress
      emit_progress_notice("5/5 Bioconda CLI tools already installed.", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "already_installed",
        env_name = env_name,
        env_path = file.path(fake_prefix, "envs", env_name),
        env_bin = fake_env_bin,
        condarc = file.path(fake_prefix, "envs", env_name, ".condarc"),
        installed = character(),
        already_installed = course_conda_tools(),
        tool_paths = stats::setNames(file.path(fake_env_bin, course_conda_tools()), course_conda_tools()),
        message = "ok"
      )
    },
    configure_env_path = function(env_bin, condabin, renviron_path, sysname, show_progress = TRUE, ...) {
      forwarded$path_show_progress <<- show_progress
      emit_progress_notice("Configured PATH and verified all 5 tools.", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "configured",
        renviron_path = renviron_path,
        renviron_updated = TRUE,
        path_line = 'PATH="..."',
        session_path = "/usr/bin",
        tool_which = character(),
        missing_tools = character(),
        outside_env = character(),
        message = "configured"
      )
    },
    init_conda_shell = function(..., show_progress = TRUE) {
      forwarded$shell_show_progress <<- show_progress
      list(ok = TRUE, status = "skipped", shell = NA_character_, message = "Shell rc update skipped.")
    },
    package_setup = function(..., ncpus = NULL, show_progress = TRUE) {
      forwarded$pkg_ncpus <<- ncpus
      forwarded$pkg_show_progress <<- show_progress
      emit_progress_notice("28/28 required R packages available.", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "already_installed",
        already_installed = "vegan",
        installed = character(),
        failed = list(cran = character(), bioconductor = character(), github = character()),
        all_failed = character(),
        message = "all installed"
      )
    }
  )

  # Test across default, CI = "true", and AGENT = "1"
  env_profiles <- list(
    default = c(CI = "", AGENT = ""),
    ci = c(CI = "true", AGENT = ""),
    agent = c(CI = "", AGENT = "1")
  )

  for (prof_name in names(env_profiles)) {
    withr::local_envvar(as.list(env_profiles[[prof_name]]))
    stdout_lines <- utils::capture.output(
      res <- capture_messages(
        conda_whats_installed(
          prefix = fake_prefix,
          renviron_path = fake_renviron,
          update_shell_rc = FALSE,
          ncpus = 2L,
          show_progress = TRUE
        )
      )
    )

    expect_length(stdout_lines, 0L)
    expect_true(res$value$ok)
    expect_identical(forwarded$pkg_ncpus, 2L)
    expect_true(forwarded$pkg_show_progress)
    expect_true(forwarded$env_show_progress)
    expect_true(forwarded$path_show_progress)
    expect_true(forwarded$shell_show_progress)

    msgs <- res$messages
    step_idx <- vapply(
      1:6,
      function(k) {
        hits <- grep(sprintf("^\\[Step %d/6\\]", k), msgs)
        if (length(hits) == 0L) NA_integer_ else hits[1L]
      },
      integer(1L)
    )
    expect_false(anyNA(step_idx))
    expect_true(all(diff(step_idx) > 0L))

    expect_true(any(grepl("done in [0-9]+\\.[0-9]s\\.", msgs)))
    expect_true(any(grepl("completed successfully in [0-9]+\\.[0-9]s\\.", msgs)))

    # Strict D9 cleanliness: zero carriage returns (\r) and zero ANSI escape sequences
    expect_false(any(grepl("\r", msgs, fixed = TRUE)), info = prof_name)
    expect_false(any(grepl("\033\\[", msgs)), info = prof_name)
  }
})

test_that("package_setup with show_progress = TRUE emits counted/elapsed plain-newline notices without CR or ANSI", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  withr::local_options(list(Ncpus = NULL))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  pkgs <- course_r_packages()
  env_profiles <- list(
    default = c(CI = "", AGENT = ""),
    ci = c(CI = "true", AGENT = ""),
    agent = c(CI = "", AGENT = "1")
  )

  for (prof_name in names(env_profiles)) {
    withr::local_envvar(as.list(env_profiles[[prof_name]]))
    state_pkg <- c(pkgs$cran[-1L], pkgs$bioconductor[-1L])
    pkg_stdout <- utils::capture.output(
      pkg_cap <- capture_messages(
        package_setup(
          installed_fn = function() state_pkg,
          cran_install_fn = function(p) state_pkg <<- union(state_pkg, p),
          bioc_install_fn = function(p) state_pkg <<- union(state_pkg, p),
          github_install_fn = function(url) state_pkg <<- union(state_pkg, "compGenomRData"),
          sysname = "Darwin",
          machine = "arm64",
          probe_url_fn = function(url, user_agent) FALSE,
          ncpus = 2L,
          show_progress = TRUE
        )
      )
    )
    expect_length(pkg_stdout, 0L)
    expect_true(pkg_cap$value$ok)
    expect_true(any(grepl("Installing 1/10 missing CRAN package\\(s\\) \\(using Ncpus = 2\\)", pkg_cap$messages)), info = prof_name)
    expect_true(any(grepl("Installing 1/17 missing Bioconductor package\\(s\\) \\(using Ncpus = 2\\)", pkg_cap$messages)), info = prof_name)
    expect_true(any(grepl("Installing 1/1 GitHub package 'compGenomRData'", pkg_cap$messages)), info = prof_name)
    expect_true(any(grepl("done in [0-9]+\\.[0-9]s\\.", pkg_cap$messages)), info = prof_name)
    expect_false(any(grepl("\r", pkg_cap$messages, fixed = TRUE)), info = prof_name)
    expect_false(any(grepl("\033\\[", pkg_cap$messages)), info = prof_name)
  }
})

test_that("show_progress = FALSE silences informational messages while keeping D5 schema and warnings", {
  withr::local_envvar(
    MAKEFLAGS = "",
    R_MAKEVARS_USER = file.path(withr::local_tempdir(), "nonexistent-makevars"),
    BIOL4315_COMPGENOMRDATA_URL = ""
  )
  withr::local_options(list(Ncpus = NULL))
  local_mocked_bindings(
    detect_effective_cores = function(...) 4L,
    detect_available_mem_gb = function(...) 8
  )

  # 1. package_setup(show_progress = FALSE): zero messages on success and failure, warning still emitted
  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)

  pkg_quiet_ok <- capture_messages(
    package_setup(
      installed_fn = function() all_pkgs,
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE,
      show_progress = FALSE
    )
  )
  expect_true(pkg_quiet_ok$value$ok)
  expect_length(pkg_quiet_ok$messages, 0L)

  expect_warning(
    pkg_quiet_fail <- capture_messages(
      package_setup(
        installed_fn = function() setdiff(all_pkgs, "vegan"),
        cran_install_fn = function(p) stop("simulated cran fail"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE,
        show_progress = FALSE
      )
    ),
    "simulated cran fail"
  )
  expect_false(pkg_quiet_fail$value$ok)
  expect_length(pkg_quiet_fail$messages, 0L)

  # 2. conda_whats_installed(show_progress = FALSE): zero messages, exact D5 schema, warnings preserved
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "mf")
  fake_env_bin <- file.path(fake_prefix, "envs", "biol4315", "bin")
  fake_renviron <- file.path(tmp_dir, "test.Renviron")
  fake_platform <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )

  local_mocked_bindings(
    assert_supported_os = function(...) invisible(TRUE),
    resolve_platform = function(...) fake_platform,
    run_preflight_checks = function(...) list(ok = TRUE, checks = list(), warnings = character()),
    find_conda_prefix = function(prefix = NULL, ...) {
      list(
        found = TRUE,
        prefix = fake_prefix,
        conda_bin = file.path(fake_prefix, "bin", "conda"),
        mamba_bin = file.path(fake_prefix, "bin", "mamba"),
        source = "explicit_prefix"
      )
    },
    setup_conda_env = function(conda_info, env_name = "biol4315", show_progress = TRUE, ...) {
      emit_progress_notice("env notice", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "already_installed",
        env_name = env_name,
        env_path = file.path(fake_prefix, "envs", env_name),
        env_bin = fake_env_bin,
        condarc = file.path(fake_prefix, "envs", env_name, ".condarc"),
        installed = character(),
        already_installed = course_conda_tools(),
        tool_paths = stats::setNames(file.path(fake_env_bin, course_conda_tools()), course_conda_tools()),
        message = "ok"
      )
    },
    configure_env_path = function(env_bin, condabin, renviron_path, sysname, show_progress = TRUE, ...) {
      emit_progress_notice("path notice", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "configured",
        renviron_path = renviron_path,
        renviron_updated = TRUE,
        path_line = 'PATH="..."',
        session_path = "/usr/bin",
        tool_which = character(),
        missing_tools = character(),
        outside_env = character(),
        message = "configured"
      )
    },
    init_conda_shell = function(..., show_progress = TRUE) {
      list(ok = TRUE, status = "skipped", shell = NA_character_, message = "skipped")
    },
    package_setup = function(..., show_progress = TRUE) {
      emit_progress_notice("pkg notice", show_progress = show_progress)
      list(
        ok = TRUE,
        status = "already_installed",
        already_installed = "vegan",
        installed = character(),
        failed = list(cran = character(), bioconductor = character(), github = character()),
        all_failed = character(),
        message = "all installed"
      )
    }
  )

  quiet_ok <- capture_messages(
    conda_whats_installed(
      prefix = fake_prefix,
      renviron_path = fake_renviron,
      update_shell_rc = FALSE,
      show_progress = FALSE
    )
  )
  expect_length(quiet_ok$messages, 0L)
  expect_true(quiet_ok$value$ok)
  expect_identical(
    names(quiet_ok$value),
    c("ok", "platform", "conda", "env", "path", "shell_init", "r_packages")
  )

  # Partial failure with show_progress = FALSE still emits warning() and zero messages
  local_mocked_bindings(
    package_setup = function(..., show_progress = TRUE) {
      list(
        ok = FALSE,
        status = "partial_failure",
        already_installed = character(),
        installed = character(),
        failed = list(cran = "vegan", bioconductor = character(), github = character()),
        all_failed = "vegan",
        message = "Failed to install 1 R package(s): vegan"
      )
    }
  )

  expect_warning(
    quiet_fail <- capture_messages(
      conda_whats_installed(
        prefix = fake_prefix,
        renviron_path = fake_renviron,
        update_shell_rc = FALSE,
        show_progress = FALSE
      )
    ),
    "Failed to install 1 R package\\(s\\): vegan"
  )
  expect_length(quiet_fail$messages, 0L)
  expect_false(quiet_fail$value$ok)
  expect_identical(
    names(quiet_fail$value),
    c("ok", "platform", "conda", "env", "path", "shell_init", "r_packages")
  )
})

test_that("conda_whats_installed fails fast on invalid ncpus or show_progress before running steps", {
  resolve_called <- FALSE
  local_mocked_bindings(
    assert_supported_os = function(...) invisible(TRUE),
    resolve_platform = function(...) {
      resolve_called <<- TRUE
      stop("resolve_platform should not be reached")
    }
  )

  for (bad_ncpus in list(0, -1, 1.5, "2", NA, Inf, c(1, 2))) {
    expect_error(
      conda_whats_installed(ncpus = bad_ncpus),
      "'ncpus' must be NULL or a single finite positive integer",
      fixed = TRUE
    )
  }

  for (bad_prog in list(NA, "yes", 1, c(TRUE, FALSE), NULL)) {
    expect_error(
      conda_whats_installed(show_progress = bad_prog),
      "'show_progress' must be a single non-NA logical value",
      fixed = TRUE
    )
  }

  expect_false(resolve_called)
})
