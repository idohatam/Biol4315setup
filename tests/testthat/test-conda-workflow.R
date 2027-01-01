test_that("find_conda_prefix respects explicit prefix isolation and default probe priority", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_home <- file.path(tmp_dir, "home")
  withr::local_envvar(HOME = fake_home, R_USER = fake_home)

  mf_prefix <- path.expand("~/miniforge3")
  mc_prefix <- path.expand("~/miniconda3")
  mb_prefix <- path.expand("~/mambaforge")
  path_prefix <- file.path(tmp_dir, "opt", "conda-root")
  explicit_prefix <- file.path(tmp_dir, "isolated-prefix")

  # Explicit prefix never falls back to ~/miniforge3 or PATH
  res_explicit_miss <- find_conda_prefix(
    prefix = explicit_prefix,
    which_fn = function(x) file.path(path_prefix, "condabin", "conda"),
    file_exists_fn = function(p) p %in% c(
      file.path(mf_prefix, "bin", "conda"),
      file.path(path_prefix, "bin", "conda")
    ),
    is_executable_fn = function(p) FALSE
  )
  expect_false(res_explicit_miss$found)
  expect_identical(res_explicit_miss$prefix, explicit_prefix)
  expect_identical(res_explicit_miss$source, "explicit_prefix")
  expect_identical(res_explicit_miss$conda_bin, NA_character_)

  # Explicit prefix found with mamba
  res_explicit_hit <- find_conda_prefix(
    prefix = paste0(explicit_prefix, "/"),
    which_fn = function(x) "",
    file_exists_fn = function(p) identical(p, file.path(explicit_prefix, "bin", "conda")),
    is_executable_fn = function(p) identical(p, file.path(explicit_prefix, "bin", "mamba"))
  )
  expect_true(res_explicit_hit$found)
  expect_identical(res_explicit_hit$prefix, explicit_prefix)
  expect_identical(res_explicit_hit$conda_bin, file.path(explicit_prefix, "bin", "conda"))
  expect_identical(res_explicit_hit$mamba_bin, file.path(explicit_prefix, "bin", "mamba"))

  # Priority 1: ~/miniforge3 over ~/miniconda3
  res_mf <- find_conda_prefix(
    prefix = NULL,
    which_fn = function(x) "",
    file_exists_fn = function(p) p %in% c(
      file.path(mf_prefix, "bin", "conda"),
      file.path(mc_prefix, "bin", "conda")
    ),
    is_executable_fn = function(p) p %in% c(
      file.path(mf_prefix, "bin", "conda"),
      file.path(mf_prefix, "bin", "mamba")
    ),
    is_writable_fn = function(p) TRUE
  )
  expect_true(res_mf$found)
  expect_identical(res_mf$source, "~/miniforge3")
  expect_identical(res_mf$prefix, mf_prefix)

  # Priority 2: ~/miniconda3 over ~/mambaforge
  res_mc <- find_conda_prefix(
    prefix = NULL,
    which_fn = function(x) "",
    file_exists_fn = function(p) p %in% c(
      file.path(mc_prefix, "bin", "conda"),
      file.path(mb_prefix, "bin", "conda")
    ),
    is_executable_fn = function(p) identical(p, file.path(mc_prefix, "bin", "conda")),
    is_writable_fn = function(p) TRUE
  )
  expect_true(res_mc$found)
  expect_identical(res_mc$source, "~/miniconda3")
  expect_identical(res_mc$mamba_bin, NA_character_)

  # Priority 3: ~/mambaforge
  res_mb <- find_conda_prefix(
    prefix = NULL,
    which_fn = function(x) "",
    file_exists_fn = function(p) identical(p, file.path(mb_prefix, "bin", "conda")),
    is_executable_fn = function(p) identical(p, file.path(mb_prefix, "bin", "conda")),
    is_writable_fn = function(p) TRUE
  )
  expect_true(res_mb$found)
  expect_identical(res_mb$source, "~/mambaforge")

  # Priority 4: PATH (condabin/conda -> <prefix>/bin/conda)
  res_path <- find_conda_prefix(
    prefix = NULL,
    which_fn = function(x) file.path(path_prefix, "condabin", "conda"),
    file_exists_fn = function(p) identical(p, file.path(path_prefix, "bin", "conda")),
    is_executable_fn = function(p) identical(p, file.path(path_prefix, "bin", "conda")),
    is_writable_fn = function(p) TRUE
  )
  expect_true(res_path$found)
  expect_identical(res_path$source, "PATH")
  expect_identical(res_path$prefix, path_prefix)

  # Default when none found -> ~/miniforge3
  res_default <- find_conda_prefix(
    prefix = NULL,
    which_fn = function(x) "",
    file_exists_fn = function(p) FALSE,
    is_executable_fn = function(p) FALSE
  )
  expect_false(res_default$found)
  expect_identical(res_default$source, "default")
  expect_identical(res_default$prefix, mf_prefix)

  expect_error(find_conda_prefix(prefix = ""), "single non-empty character string", fixed = TRUE)
})

test_that("resolve_conda_solver prefers mamba and conda_subprocess_env isolates root vars", {
  info_both <- list(
    conda_bin = "/tmp/mf/bin/conda",
    mamba_bin = "/tmp/mf/bin/mamba"
  )
  expect_identical(
    resolve_conda_solver(info_both, is_executable_fn = function(p) TRUE),
    "/tmp/mf/bin/mamba"
  )
  expect_identical(
    resolve_conda_solver(info_both, is_executable_fn = function(p) FALSE),
    "/tmp/mf/bin/conda"
  )
  expect_identical(resolve_conda_bin(info_both), "/tmp/mf/bin/conda")
  expect_error(
    resolve_conda_bin(list(conda_bin = NA_character_)),
    "No valid 'conda' executable",
    fixed = TRUE
  )

  env_vars <- conda_subprocess_env("/tmp/mf///")
  expect_identical(
    env_vars,
    c(
      "MAMBA_ROOT_PREFIX=/tmp/mf",
      "CONDA_ROOT_PREFIX=/tmp/mf",
      "CONDA_CHANNEL_PRIORITY=strict"
    )
  )
})

test_that("install_miniforge rejects spaces, cleans temp installer on errors, and runs bash", {
  platform <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )
  fake_root <- "/tmp/biol4315-test-mf"

  expect_error(
    install_miniforge(prefix = file.path(fake_root, "path with spaces"), platform = platform),
    "cannot contain whitespace",
    fixed = TRUE
  )

  # Download failure still cleans up any partial temp .sh installer
  dl_dest <- NULL
  expect_error(
    suppressMessages(
      install_miniforge(
        prefix = file.path(fake_root, "dl-fail"),
        platform = platform,
        download_fn = function(url, destfile) {
          dl_dest <<- destfile
          writeLines("partial installer", destfile)
          stop("simulated network failure")
        },
        file_exists_fn = function(p) file.exists(p)
      )
    ),
    "Failed to download Miniforge3 installer",
    fixed = TRUE
  )
  expect_true(is.character(dl_dest) && nzchar(dl_dest))
  expect_false(file.exists(dl_dest))

  # Non-zero bash exit cleans up temp .sh installer and reports captured tail
  bash_dest <- NULL
  err_bash <- expect_error(
    suppressMessages(
      install_miniforge(
        prefix = file.path(fake_root, "bash-fail"),
        platform = platform,
        download_fn = function(url, destfile) {
          bash_dest <<- destfile
          writeLines("#!/bin/sh\necho fake", destfile)
        },
        runner = function(command, args, env) {
          list(status = 13L, output = c("line 1", "disk full error"))
        },
        file_exists_fn = function(p) {
          identical(p, bash_dest)
        }
      )
    ),
    "exit status 13",
    fixed = TRUE
  )
  expect_match(conditionMessage(err_bash), "disk full error", fixed = TRUE)
  expect_false(file.exists(bash_dest))

  # Reusing an existing Conda prefix makes zero download or bash calls
  reuse_prefix <- file.path(fake_root, "mf-reuse")
  res_reuse <- install_miniforge(
    prefix = reuse_prefix,
    platform = platform,
    download_fn = function(url, destfile) stop("download should not run when reusing"),
    runner = function(command, args, env) stop("bash should not run when reusing"),
    file_exists_fn = function(p) identical(p, file.path(reuse_prefix, "bin", "conda")),
    is_executable_fn = function(p) identical(p, file.path(reuse_prefix, "bin", "mamba"))
  )
  expect_true(res_reuse$ok)
  expect_identical(res_reuse$status, "reused")
  expect_false(res_reuse$installed)
  expect_true(res_reuse$reused)

  # Successful install passes expected bash arguments and isolated env
  ok_prefix <- file.path(fake_root, "mf-ok")
  captured <- NULL
  ok_dest <- NULL
  bash_ran <- FALSE
  res <- suppressMessages(
    install_miniforge(
      prefix = ok_prefix,
      platform = platform,
      download_fn = function(url, destfile) {
        ok_dest <<- destfile
        writeLines("#!/bin/sh\nexit 0", destfile)
      },
      runner = function(command, args, env) {
        bash_ran <<- TRUE
        captured <<- list(command = command, args = args, env = env)
        list(status = 0L, output = "installation finished.")
      },
      file_exists_fn = function(p) {
        identical(p, ok_dest) || (isTRUE(bash_ran) && identical(p, file.path(ok_prefix, "bin", "conda")))
      },
      is_executable_fn = function(p) {
        isTRUE(bash_ran) && identical(p, file.path(ok_prefix, "bin", "mamba"))
      }
    )
  )
  expect_true(res$ok)
  expect_identical(res$status, "installed")
  expect_true(res$installed)
  expect_false(res$reused)
  expect_identical(captured$command, "bash")
  expect_identical(captured$args[-1L], c("-b", "-u", "-p", ok_prefix))
  expect_true(paste0("MAMBA_ROOT_PREFIX=", ok_prefix) %in% captured$env)
  expect_false(file.exists(ok_dest))
})

test_that("parse_conda_list_packages performs exact column-1 matching without substring false positives", {
  sample_out <- c(
    "# packages in environment at /tmp/mf/envs/biol4315:",
    "#",
    "# Name                    Version                   Build  Channel",
    "   ",
    "samtools-extra            1.0                       h0     bioconda",
    "libbwa                    0.7.17                    h1     bioconda",
    "my-hisat2                 2.2.1                     h2     bioconda",
    "samtools                  1.20                      h3     bioconda",
    "bwa                       0.7.18                    h4     bioconda",
    "samtools                  1.20                      h3     bioconda"
  )

  pkgs <- parse_conda_list_packages(sample_out)
  expect_identical(pkgs, c("samtools-extra", "libbwa", "my-hisat2", "samtools", "bwa"))
  expect_false("hisat2" %in% pkgs)
  expect_false("bowtie2" %in% pkgs)
  expect_identical(parse_conda_list_packages(character()), character())
  expect_identical(parse_conda_list_packages(c("# only comments", "  ")), character())
})

test_that("setup_conda_env handles fresh create, partial resume, no-op, errors, and condarc", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  prefix <- file.path(tmp_dir, "mf")
  conda_info <- list(
    prefix = prefix,
    conda_bin = file.path(prefix, "bin", "conda"),
    mamba_bin = file.path(prefix, "bin", "mamba")
  )
  tools <- course_conda_tools()

  # 1. Fresh create
  calls_create <- list()
  res_create <- suppressMessages(
    setup_conda_env(
      conda_info = conda_info,
      env_name = "biol4315",
      tools = tools,
      runner = function(command, args, env) {
        calls_create[[length(calls_create) + 1L]] <<- list(command = command, args = args, env = env)
        list(status = 0L, output = "created")
      },
      dir_exists_fn = function(p) FALSE,
      is_executable_fn = function(p) TRUE
    )
  )
  expect_true(res_create$ok)
  expect_identical(res_create$status, "created")
  expect_identical(res_create$installed, tools)
  expect_length(res_create$already_installed, 0L)
  expect_length(calls_create, 1L)
  expect_identical(calls_create[[1L]]$command, conda_info$mamba_bin)
  expect_identical(
    calls_create[[1L]]$args,
    c(
      "create", "-y", "-p", file.path(prefix, "envs", "biol4315"),
      "--override-channels", "-c", "conda-forge", "-c", "bioconda",
      tools
    )
  )
  condarc_lines <- readLines(res_create$condarc, warn = FALSE)
  expect_identical(
    condarc_lines,
    c("channels:", "  - conda-forge", "  - bioconda", "channel_priority: strict")
  )

  # 2. Partial-install resume (2 of 5 already installed -> installs only missing 3)
  calls_resume <- list()
  res_resume <- suppressMessages(
    setup_conda_env(
      conda_info = conda_info,
      env_name = "biol4315",
      tools = tools,
      runner = function(command, args, env) {
        calls_resume[[length(calls_resume) + 1L]] <<- list(command = command, args = args)
        if (identical(args[1L], "list")) {
          list(status = 0L, output = c("# header", "samtools 1.20 h0 bioconda", "bwa 0.7.18 h1 bioconda"))
        } else {
          list(status = 0L, output = "installed missing")
        }
      },
      dir_exists_fn = function(p) TRUE,
      is_executable_fn = function(p) TRUE
    )
  )
  expect_true(res_resume$ok)
  expect_identical(res_resume$status, "updated")
  expect_identical(res_resume$already_installed, c("samtools", "bwa"))
  expect_identical(res_resume$installed, c("hisat2", "bowtie2", "wget"))
  expect_length(calls_resume, 2L)
  expect_identical(calls_resume[[1L]]$command, conda_info$conda_bin)
  expect_identical(calls_resume[[1L]]$args, c("list", "-p", file.path(prefix, "envs", "biol4315")))
  expect_identical(calls_resume[[2L]]$command, conda_info$mamba_bin)
  expect_identical(
    calls_resume[[2L]]$args,
    c(
      "install", "-y", "-p", file.path(prefix, "envs", "biol4315"),
      "--override-channels", "-c", "conda-forge", "-c", "bioconda",
      "hisat2", "bowtie2", "wget"
    )
  )

  # 3. Full already-installed no-op
  calls_noop <- list()
  res_noop <- suppressMessages(
    setup_conda_env(
      conda_info = conda_info,
      env_name = "biol4315",
      tools = tools,
      runner = function(command, args, env) {
        calls_noop[[length(calls_noop) + 1L]] <<- list(command = command, args = args)
        list(status = 0L, output = paste(tools, "1.0 h0 bioconda"))
      },
      dir_exists_fn = function(p) TRUE,
      is_executable_fn = function(p) TRUE
    )
  )
  expect_true(res_noop$ok)
  expect_identical(res_noop$status, "already_installed")
  expect_length(res_noop$installed, 0L)
  expect_identical(res_noop$already_installed, tools)
  expect_length(calls_noop, 1L)

  # 4. Non-zero solver exit-code propagation
  expect_error(
    suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) {
          list(status = 1L, output = c("LibMambaUnsatisfiableError", "conflict"))
        },
        dir_exists_fn = function(p) FALSE,
        is_executable_fn = function(p) TRUE
      )
    ),
    "exit status 1",
    fixed = TRUE
  )

  # 5. Missing binary check after install
  expect_error(
    suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) list(status = 0L, output = "ok"),
        dir_exists_fn = function(p) FALSE,
        is_executable_fn = function(p) !grepl("bowtie2$", p)
      )
    ),
    "bowtie2",
    fixed = TRUE
  )
})

test_that("init_conda_shell skips when disabled and runs OS-appropriate conda init", {
  calls <- list()
  fake_runner <- function(command, args, env) {
    calls[[length(calls) + 1L]] <<- list(command = command, args = args, env = env)
    list(status = 0L, output = "no change")
  }

  skipped <- init_conda_shell(
    conda_bin = "/tmp/mf/bin/conda",
    prefix = "/tmp/mf",
    update_shell_rc = FALSE,
    sysname = "Darwin",
    runner = fake_runner
  )
  expect_true(skipped$ok)
  expect_identical(skipped$status, "skipped")
  expect_identical(skipped$shell, NA_character_)
  expect_length(calls, 0L)

  mac_init <- suppressMessages(
    init_conda_shell(
      conda_bin = "/tmp/mf/bin/conda",
      prefix = "/tmp/mf",
      update_shell_rc = TRUE,
      sysname = "Darwin",
      shell_env = "",
      runner = fake_runner
    )
  )
  expect_true(mac_init$ok)
  expect_identical(mac_init$status, "initialized")
  expect_identical(mac_init$shell, "zsh")
  expect_identical(calls[[1L]]$command, "/tmp/mf/bin/conda")
  expect_identical(calls[[1L]]$args, c("init", "zsh"))

  linux_init <- suppressMessages(
    init_conda_shell(
      conda_bin = "/tmp/mf/bin/conda",
      prefix = "/tmp/mf",
      update_shell_rc = TRUE,
      sysname = "Linux",
      shell_env = "",
      runner = fake_runner
    )
  )
  expect_true(linux_init$ok)
  expect_identical(linux_init$shell, "bash")
  expect_identical(calls[[2L]]$args, c("init", "bash"))

  fail_init <- suppressMessages(
    init_conda_shell(
      conda_bin = "/tmp/mf/bin/conda",
      prefix = "/tmp/mf",
      update_shell_rc = TRUE,
      sysname = "Linux",
      shell_env = "/bin/bash",
      runner = function(command, args, env) list(status = 2L, output = "permission denied")
    )
  )
  expect_false(fail_init$ok)
  expect_identical(fail_init$status, "failed")
  expect_match(fail_init$message, "exit status 2", fixed = TRUE)
})

test_that("conda_whats_installed returns structured v0.2.0 schema on pass and partial failure", {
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

  # Full pass scenario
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
    setup_conda_env = function(conda_info, env_name = "biol4315", ...) {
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
    configure_env_path = function(env_bin, condabin, renviron_path, sysname, ...) {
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
    init_conda_shell = function(...) {
      list(ok = TRUE, status = "skipped", shell = NA_character_, message = "skipped")
    },
    package_setup = function(...) {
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

  report_ok <- suppressMessages(
    conda_whats_installed(
      prefix = fake_prefix,
      renviron_path = fake_renviron,
      update_shell_rc = FALSE
    )
  )
  expect_identical(
    names(report_ok),
    c("ok", "platform", "conda", "env", "path", "shell_init", "r_packages")
  )
  expect_true(report_ok$ok)
  expect_identical(report_ok$platform$subdir, "linux-64")
  expect_identical(report_ok$conda$status, "reused")
  expect_identical(report_ok$shell_init$status, "skipped")

  # Partial R-package failure scenario -> warning + ok = FALSE
  local_mocked_bindings(
    package_setup = function(...) {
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
    report_fail <- suppressMessages(
      conda_whats_installed(
        prefix = fake_prefix,
        renviron_path = fake_renviron,
        update_shell_rc = FALSE
      )
    ),
    "Failed to install 1 R package\\(s\\): vegan"
  )
  expect_false(report_fail$ok)
  expect_false(report_fail$r_packages$ok)
  expect_identical(report_fail$r_packages$all_failed, "vegan")
})

test_that("default_download_file validates retry parameters and configures curl timeouts with retries", {
  tmp_dir <- withr::local_tempdir()
  dest <- file.path(tmp_dir, "Miniforge3.sh")
  test_url <- "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-x86_64.sh"

  # Parameter validation
  for (bad_attempts in list(0, -1, 1.5, NA_integer_, Inf, "3", c(1, 2))) {
    expect_error(
      default_download_file(test_url, dest, max_attempts = bad_attempts),
      "'max_attempts' must be a single finite positive integer",
      fixed = TRUE
    )
  }
  for (bad_backoff in list(-0.5, NA_real_, Inf, "2", c(1, 2))) {
    expect_error(
      default_download_file(test_url, dest, backoff_base = bad_backoff),
      "'backoff_base' must be a single finite non-negative number",
      fixed = TRUE
    )
  }

  # 1. curl path succeeds on attempt 1 and passes followlocation + connect/stall timeouts
  captured_handle <- NULL
  captured_dl <- NULL
  sleeps <- numeric()
  local_mocked_bindings(
    new_handle = function(...) {
      captured_handle <<- list(...)
      structure(list(), class = "curl_handle")
    },
    curl_download = function(url, destfile, handle = NULL, ...) {
      captured_dl <<- list(url = url, destfile = destfile, handle = handle)
      writeLines("ok installer", destfile)
      destfile
    },
    .package = "curl"
  )

  ret1 <- default_download_file(
    url = test_url,
    destfile = dest,
    use_curl_pkg = TRUE,
    sleep_fn = function(s) sleeps <<- c(sleeps, s)
  )
  expect_identical(ret1, dest)
  expect_true(file.exists(dest))
  expect_length(sleeps, 0L)
  expect_true(captured_handle$followlocation)
  expect_identical(captured_handle$connecttimeout, 30L)
  expect_identical(captured_handle$low_speed_limit, 1024L)
  expect_identical(captured_handle$low_speed_time, 60L)
  expect_identical(captured_dl$url, test_url)
  expect_identical(captured_dl$destfile, dest)

  # 2. Transient failure on attempt 1 deletes partial destfile, sleeps backoff_base, succeeds on attempt 2
  dest2 <- file.path(tmp_dir, "Miniforge3-attempt2.sh")
  attempt_n <- 0L
  existed_on_retry <- NA
  sleeps2 <- numeric()
  msgs2 <- character()
  local_mocked_bindings(
    new_handle = function(...) structure(list(), class = "curl_handle"),
    curl_download = function(url, destfile, handle = NULL, ...) {
      attempt_n <<- attempt_n + 1L
      if (attempt_n == 1L) {
        writeLines("corrupt partial", destfile)
        stop("Recv failure: Connection reset by peer")
      }
      existed_on_retry <<- file.exists(destfile)
      writeLines("complete installer", destfile)
      destfile
    },
    .package = "curl"
  )

  ret2 <- withCallingHandlers(
    default_download_file(
      url = test_url,
      destfile = dest2,
      max_attempts = 3L,
      backoff_base = 2,
      use_curl_pkg = TRUE,
      sleep_fn = function(s) sleeps2 <<- c(sleeps2, s)
    ),
    message = function(m) {
      msgs2 <<- c(msgs2, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(ret2, dest2)
  expect_identical(attempt_n, 2L)
  expect_false(existed_on_retry)
  expect_identical(sleeps2, 2)
  expect_length(msgs2, 1L)
  expect_match(msgs2[1L], "attempt 1/3 failed.*retrying in 2s")
  expect_identical(readLines(dest2), "complete installer")

  # 3. Succeeds on attempt 3 with exponential backoff delays (2, 4)
  dest3 <- file.path(tmp_dir, "Miniforge3-attempt3.sh")
  attempt_n3 <- 0L
  sleeps3 <- numeric()
  local_mocked_bindings(
    new_handle = function(...) structure(list(), class = "curl_handle"),
    curl_download = function(url, destfile, handle = NULL, ...) {
      attempt_n3 <<- attempt_n3 + 1L
      if (attempt_n3 < 3L) {
        writeLines("partial", destfile)
        stop("Operation too slow")
      }
      expect_false(file.exists(destfile))
      writeLines("ok on 3", destfile)
      destfile
    },
    .package = "curl"
  )

  ret3 <- suppressMessages(
    default_download_file(
      url = test_url,
      destfile = dest3,
      max_attempts = 3L,
      backoff_base = 2,
      use_curl_pkg = TRUE,
      sleep_fn = function(s) sleeps3 <<- c(sleeps3, s)
    )
  )
  expect_identical(ret3, dest3)
  expect_identical(attempt_n3, 3L)
  expect_identical(sleeps3, c(2, 4))

  # 4. Exhausted retries delete final partial file and stop with actionable context
  dest_fail <- file.path(tmp_dir, "Miniforge3-fail.sh")
  attempt_fail <- 0L
  sleeps_fail <- numeric()
  local_mocked_bindings(
    new_handle = function(...) structure(list(), class = "curl_handle"),
    curl_download = function(url, destfile, handle = NULL, ...) {
      attempt_fail <<- attempt_fail + 1L
      writeLines("partial", destfile)
      stop(sprintf("timeout #%d", attempt_fail))
    },
    .package = "curl"
  )

  err_fail <- expect_error(
    suppressMessages(
      default_download_file(
        url = test_url,
        destfile = dest_fail,
        max_attempts = 3L,
        backoff_base = 2,
        use_curl_pkg = TRUE,
        sleep_fn = function(s) sleeps_fail <<- c(sleeps_fail, s)
      )
    ),
    "Download failed after 3 attempt\\(s\\)"
  )
  expect_identical(attempt_fail, 3L)
  expect_identical(sleeps_fail, c(2, 4))
  expect_false(file.exists(dest_fail))
  expect_match(conditionMessage(err_fail), test_url, fixed = TRUE)
  expect_match(conditionMessage(err_fail), "timeout #3", fixed = TRUE)
  expect_match(conditionMessage(err_fail), "Wi-Fi/network", fixed = TRUE)
})

test_that("default_download_file utils::download.file fallback retries and restores timeout option", {
  tmp_dir <- withr::local_tempdir()
  dest <- file.path(tmp_dir, "utils-dl.sh")
  test_url <- "https://example.org/Miniforge3.sh"

  withr::local_options(list(timeout = 45))

  # Attempt 1 returns non-zero status (with partial file); attempt 2 succeeds
  calls <- 0L
  seen_timeouts <- numeric()
  existed_on_second <- NA
  sleeps <- numeric()
  local_mocked_bindings(
    download.file = function(url, destfile, mode, quiet, ...) {
      calls <<- calls + 1L
      seen_timeouts <<- c(seen_timeouts, getOption("timeout"))
      if (calls == 1L) {
        writeLines("partial utils", destfile)
        return(1L)
      }
      existed_on_second <<- file.exists(destfile)
      writeLines("ok utils", destfile)
      0L
    },
    .package = "utils"
  )

  ret <- suppressMessages(
    default_download_file(
      url = test_url,
      destfile = dest,
      max_attempts = 3L,
      backoff_base = 1.5,
      use_curl_pkg = FALSE,
      sleep_fn = function(s) sleeps <<- c(sleeps, s)
    )
  )
  expect_identical(ret, dest)
  expect_identical(calls, 2L)
  expect_identical(seen_timeouts, c(600, 600))
  expect_false(existed_on_second)
  expect_identical(sleeps, 1.5)
  expect_identical(getOption("timeout"), 45)

  # Exhausted utils::download.file failures restore timeout and clean up destfile
  dest_fail <- file.path(tmp_dir, "utils-fail.sh")
  sleeps_fail <- numeric()
  local_mocked_bindings(
    download.file = function(url, destfile, mode, quiet, ...) {
      writeLines("bad partial", destfile)
      2L
    },
    .package = "utils"
  )

  err <- expect_error(
    suppressMessages(
      default_download_file(
        url = test_url,
        destfile = dest_fail,
        max_attempts = 2L,
        backoff_base = 1,
        use_curl_pkg = FALSE,
        sleep_fn = function(s) sleeps_fail <<- c(sleeps_fail, s)
      )
    ),
    "Download failed after 2 attempt\\(s\\)"
  )
  expect_identical(sleeps_fail, 1)
  expect_false(file.exists(dest_fail))
  expect_match(conditionMessage(err), "exited with status 2", fixed = TRUE)
  expect_identical(getOption("timeout"), 45)
})
