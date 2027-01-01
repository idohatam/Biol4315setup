# ==============================================================================
# D12: Messy-Laptop Conda Detection, Subprocess Quoting & Partial-Env Recovery
# ==============================================================================

test_that("is_writable_dir validates existing writable directories and rejects files or missing paths", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  sub_dir <- file.path(tmp_dir, "writable-sub")
  dir.create(sub_dir, recursive = TRUE, showWarnings = FALSE)
  regular_file <- file.path(tmp_dir, "not-a-dir.txt")
  writeLines("hello", regular_file)

  expect_true(is_writable_dir(sub_dir))
  expect_false(is_writable_dir(file.path(tmp_dir, "does-not-exist")))
  expect_false(is_writable_dir(regular_file))
  expect_false(is_writable_dir(""))
  expect_false(is_writable_dir(NA_character_))
})

test_that("find_conda_prefix rejects non-executable, unwritable, and spaced auto-discovered candidates", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_home <- file.path(tmp_dir, "home")
  expand_fake_home <- function(p) sub("^~(?=/|$)", fake_home, p, perl = TRUE)

  mf_prefix <- expand_fake_home("~/miniforge3")
  mc_prefix <- expand_fake_home("~/miniconda3")
  sys_conda <- file.path(tmp_dir, "opt", "anaconda3")
  spaced_conda <- file.path(tmp_dir, "my conda dir", "miniforge3")

  # 1. Non-executable ~/miniforge3/bin/conda warns and falls back to valid ~/miniconda3
  expect_warning(
    res_nonexec <- find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) "",
      file_exists_fn = function(p) p %in% c(
        file.path(mf_prefix, "bin", "conda"),
        file.path(mc_prefix, "bin", "conda")
      ),
      is_executable_fn = function(p) identical(p, file.path(mc_prefix, "bin", "conda")),
      is_writable_fn = function(p) TRUE,
      dir_exists_fn = function(p) FALSE,
      path_expand_fn = expand_fake_home
    ),
    "not executable"
  )
  expect_true(res_nonexec$found)
  expect_identical(res_nonexec$source, "~/miniconda3")
  expect_identical(res_nonexec$prefix, mc_prefix)

  # 2. Unwritable <prefix>/envs (e.g., root-owned /opt/anaconda3 on PATH) warns and falls back to default ~/miniforge3
  checked_targets <- character()
  expect_warning(
    res_ro_envs <- find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) file.path(sys_conda, "condabin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      is_executable_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      dir_exists_fn = function(p) identical(p, file.path(sys_conda, "envs")),
      is_writable_fn = function(p) {
        checked_targets <<- c(checked_targets, p)
        FALSE
      },
      path_expand_fn = expand_fake_home
    ),
    "not writable"
  )
  expect_identical(checked_targets, file.path(sys_conda, "envs"))
  expect_false(res_ro_envs$found)
  expect_identical(res_ro_envs$source, "default")
  expect_identical(res_ro_envs$prefix, mf_prefix)

  # 3. Unwritable <prefix> when <prefix>/envs does not yet exist checks <prefix> itself and skips
  checked_prefix_targets <- character()
  expect_warning(
    res_ro_root <- find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) file.path(sys_conda, "bin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      is_executable_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      dir_exists_fn = function(p) FALSE,
      is_writable_fn = function(p) {
        checked_prefix_targets <<- c(checked_prefix_targets, p)
        FALSE
      },
      path_expand_fn = expand_fake_home
    ),
    "not writable"
  )
  expect_identical(checked_prefix_targets, sys_conda)
  expect_false(res_ro_root$found)
  expect_identical(res_ro_root$source, "default")

  # 4. Auto-discovered candidate containing spaces on PATH warns and falls back to default ~/miniforge3
  expect_warning(
    res_spaced <- find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) file.path(spaced_conda, "bin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(spaced_conda, "bin", "conda")),
      is_executable_fn = function(p) identical(p, file.path(spaced_conda, "bin", "conda")),
      dir_exists_fn = function(p) FALSE,
      is_writable_fn = function(p) TRUE,
      path_expand_fn = expand_fake_home
    ),
    "whitespace"
  )
  expect_false(res_spaced$found)
  expect_identical(res_spaced$source, "default")
  expect_identical(res_spaced$prefix, mf_prefix)

  # 5. Same rejected candidate on both ~/miniforge3 and PATH emits only a single warning
  seen_warns <- character()
  res_dedup <- withCallingHandlers(
    find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) file.path(mf_prefix, "bin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(mf_prefix, "bin", "conda")),
      is_executable_fn = function(p) FALSE,
      is_writable_fn = function(p) TRUE,
      path_expand_fn = expand_fake_home
    ),
    warning = function(w) {
      seen_warns <<- c(seen_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(res_dedup$found)
  expect_length(seen_warns, 1L)

  # 6. warn = FALSE (used by read-only biol4315_doctor()) still skips unwritable Conda silently
  expect_no_warning(
    res_quiet <- find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) file.path(sys_conda, "condabin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      is_executable_fn = function(p) identical(p, file.path(sys_conda, "bin", "conda")),
      dir_exists_fn = function(p) identical(p, file.path(sys_conda, "envs")),
      is_writable_fn = function(p) FALSE,
      path_expand_fn = expand_fake_home,
      warn = FALSE
    )
  )
  expect_false(res_quiet$found)
  expect_identical(res_quiet$source, "default")

  # 7. Explicit prefix != NULL preserves strict zero-fallback even when valid ~/miniforge3 exists
  explicit_prefix <- file.path(tmp_dir, "explicit-only")
  expect_no_warning(
    res_explicit <- find_conda_prefix(
      prefix = explicit_prefix,
      which_fn = function(x) file.path(mf_prefix, "bin", "conda"),
      file_exists_fn = function(p) identical(p, file.path(mf_prefix, "bin", "conda")),
      is_executable_fn = function(p) TRUE,
      is_writable_fn = function(p) TRUE,
      path_expand_fn = expand_fake_home
    )
  )
  expect_false(res_explicit$found)
  expect_identical(res_explicit$prefix, explicit_prefix)
  expect_identical(res_explicit$source, "explicit_prefix")

  # 8. doctor_conda_status() invokes find_conda_prefix(warn = FALSE) without emitting warnings
  local_mocked_bindings(
    find_conda_prefix = function(prefix = NULL,
                                 dir_exists_fn = dir.exists,
                                 is_executable_fn = is_executable_file,
                                 is_writable_fn = is_writable_dir,
                                 warn = TRUE,
                                 ...) {
      expect_false(warn)
      list(
        found = FALSE,
        prefix = mf_prefix,
        conda_bin = NA_character_,
        mamba_bin = NA_character_,
        source = "default"
      )
    }
  )
  expect_no_warning(
    doc_conda <- doctor_conda_status(prefix = NULL, env_name = "biol4315")
  )
  expect_false(doc_conda$found)
  expect_identical(doc_conda$source, "default")
})

test_that("find_conda_prefix and install_miniforge emit macOS /Users/Shared hint when paths contain spaces", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  spaced_home <- file.path(tmp_dir, "Jane Doe")
  expand_spaced_home <- function(p) sub("^~(?=/|$)", spaced_home, p, perl = TRUE)

  # Fallback default ~/miniforge3 contains spaces -> actionable macOS hint warning
  warns <- character()
  res_default <- withCallingHandlers(
    find_conda_prefix(
      prefix = NULL,
      which_fn = function(x) "",
      file_exists_fn = function(p) FALSE,
      is_executable_fn = function(p) FALSE,
      is_writable_fn = function(p) TRUE,
      path_expand_fn = expand_spaced_home
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(res_default$found)
  expect_identical(res_default$source, "default")
  expect_identical(res_default$prefix, file.path(spaced_home, "miniforge3"))
  expect_true(any(grepl("whitespace", warns, fixed = TRUE)))
  expect_true(any(grepl('conda_whats_installed(prefix = "/Users/Shared/biol4315-conda")', warns, fixed = TRUE)))

  # install_miniforge() error includes the same copy-pasteable workaround
  platform <- resolve_platform(
    sysname = "Darwin",
    machine = "arm64",
    env = character(),
    proc_version_path = ""
  )
  err <- expect_error(
    install_miniforge(prefix = file.path(spaced_home, "miniforge3"), platform = platform),
    "cannot contain whitespace",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    'conda_whats_installed(prefix = "/Users/Shared/biol4315-conda")',
    fixed = TRUE
  )
})

test_that("prepare_system2_invocation quotes Unix and Windows arguments/env safely without double-quoting command", {
  cmd_spaced <- "/tmp/my dir/my tool"
  args_raw <- c("-p", "/tmp/path with spaces", "it's quoted")
  env_raw <- c(
    "TMPDIR=/tmp/my tmp dir/sub",
    "COMPLEX=a=b c",
    "EMPTY=",
    "QUOTE_VAL=/tmp/Jane's Laptop/tmp",
    "NOEQUALS"
  )

  # Unix quoting: command unquoted (base::system2 quotes command), args & env values sh-quoted
  inv_unix <- prepare_system2_invocation(
    command = cmd_spaced,
    args = args_raw,
    env = env_raw,
    os_type = "unix"
  )
  expect_identical(inv_unix$command, cmd_spaced)
  expect_identical(inv_unix$args, shQuote(args_raw, type = "sh"))
  expect_identical(
    inv_unix$env,
    c(
      paste0("TMPDIR=", shQuote("/tmp/my tmp dir/sub", type = "sh")),
      paste0("COMPLEX=", shQuote("a=b c", type = "sh")),
      paste0("EMPTY=", shQuote("", type = "sh")),
      paste0("QUOTE_VAL=", shQuote("/tmp/Jane's Laptop/tmp", type = "sh")),
      "NOEQUALS"
    )
  )

  # Empty args and env stay empty character vectors
  inv_empty <- prepare_system2_invocation(command = "echo", os_type = "unix")
  expect_identical(inv_empty$command, "echo")
  expect_identical(inv_empty$args, character())
  expect_identical(inv_empty$env, character())

  # Windows quoting: command unquoted, args cmd-quoted, env values NOT wrapped in literal quotes
  inv_win <- prepare_system2_invocation(
    command = cmd_spaced,
    args = args_raw,
    env = env_raw,
    os_type = "windows"
  )
  expect_identical(inv_win$command, cmd_spaced)
  expect_identical(inv_win$args, shQuote(args_raw, type = "cmd"))
  expect_identical(inv_win$env, env_raw)

  # Mocked runner receives raw unquoted command, args, env and returns raw command/args
  captured <- NULL
  res_mock <- run_cmd(
    command = cmd_spaced,
    args = args_raw,
    env = env_raw,
    runner = function(command, args, env) {
      captured <<- list(command = command, args = args, env = env)
      list(status = 0L, output = "ok")
    }
  )
  expect_true(res_mock$ok)
  expect_identical(captured$command, cmd_spaced)
  expect_identical(captured$args, args_raw)
  expect_identical(captured$env, env_raw)
  expect_identical(res_mock$command, cmd_spaced)
  expect_identical(res_mock$args, args_raw)
})

test_that("run_cmd live Unix subprocess handles spaces in command path, args, single quotes, and TMPDIR env", {
  skip_on_os("windows")

  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  spaced_dir <- file.path(tmp_dir, "dir with spaces")
  spaced_tmp <- file.path(tmp_dir, "tmp with spaces", "sub dir")
  dir.create(spaced_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(spaced_tmp, recursive = TRUE, showWarnings = FALSE)

  script_path <- file.path(spaced_dir, "echo probe.sh")
  writeLines(
    c(
      "#!/bin/sh",
      "printf 'ARG1=%s\\n' \"$1\"",
      "printf 'ARG2=%s\\n' \"$2\"",
      "printf 'TMPDIR=%s\\n' \"$TMPDIR\"",
      "printf 'CUSTOM=%s\\n' \"$BIOL4315_TEST_VAR\""
    ),
    script_path
  )
  Sys.chmod(script_path, mode = "0755")

  res <- run_cmd(
    command = script_path,
    args = c("hello world", "it's a spaced arg"),
    env = c(
      paste0("TMPDIR=", spaced_tmp),
      "BIOL4315_TEST_VAR=value with spaces & symbols"
    )
  )

  expect_true(res$ok)
  expect_identical(res$status, 0L)
  expect_identical(res$command, script_path)
  expect_identical(res$args, c("hello world", "it's a spaced arg"))
  expect_identical(
    res$output,
    c(
      "ARG1=hello world",
      "ARG2=it's a spaced arg",
      paste0("TMPDIR=", spaced_tmp),
      "CUSTOM=value with spaces & symbols"
    )
  )

  # check_disk_space_preflight works on a real directory containing spaces without double-quoting
  chk_disk <- check_disk_space_preflight(
    path = spaced_dir,
    min_gb = 0.001,
    sysname = Sys.info()[["sysname"]]
  )
  expect_true(chk_disk$ok)
  expect_true(is.numeric(chk_disk$avail_gb) && is.finite(chk_disk$avail_gb) && chk_disk$avail_gb >= 0)
  expect_identical(chk_disk$target_dir, spaced_dir)
})

test_that("setup_conda_env self-heals partial environments and provides cleanup commands on corruption", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  prefix <- file.path(tmp_dir, "mf")
  env_path <- file.path(prefix, "envs", "biol4315")
  conda_info <- list(
    prefix = prefix,
    conda_bin = file.path(prefix, "bin", "conda"),
    mamba_bin = file.path(prefix, "bin", "mamba")
  )
  tools <- course_conda_tools()
  expected_d5_names <- c(
    "ok", "status", "env_name", "env_path", "env_bin",
    "condarc", "installed", "already_installed", "tool_paths", "message"
  )

  # 1. conda-meta exists, conda list reports all 5 tools, yet samtools & bowtie2 binaries are missing on disk
  #    -> warns, runs --force-reinstall for broken binaries, recovers cleanly preserving D5 schema
  repaired <- FALSE
  calls_broken <- list()
  expect_warning(
    res_broken <- suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) {
          calls_broken[[length(calls_broken) + 1L]] <<- list(command = command, args = args)
          if (identical(args[1L], "list")) {
            list(status = 0L, output = paste(tools, "1.0 h0 bioconda"))
          } else {
            repaired <<- TRUE
            list(status = 0L, output = "reinstalled")
          }
        },
        dir_exists_fn = function(p) TRUE,
        is_executable_fn = function(p) {
          if (identical(p, conda_info$mamba_bin)) return(TRUE)
          if (isTRUE(repaired)) return(TRUE)
          !(basename(p) %in% c("samtools", "bowtie2"))
        }
      )
    ),
    "partial or interrupted Conda environment"
  )
  expect_true(res_broken$ok)
  expect_identical(res_broken$status, "updated")
  expect_identical(names(res_broken), expected_d5_names)
  expect_identical(res_broken$installed, c("samtools", "bowtie2"))
  expect_identical(res_broken$already_installed, c("hisat2", "bwa", "wget"))
  expect_length(calls_broken, 2L)
  expect_identical(
    calls_broken[[2L]]$args,
    c(
      "install", "-y", "-p", env_path,
      "--override-channels", "-c", "conda-forge", "-c", "bioconda",
      "--force-reinstall",
      "samtools", "bowtie2"
    )
  )

  # 2. conda-meta exists, conda list shows 0 tools and all binaries are missing on disk -> warns & installs all 5
  repaired_empty <- FALSE
  calls_empty <- list()
  expect_warning(
    res_empty <- suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) {
          calls_empty[[length(calls_empty) + 1L]] <<- list(command = command, args = args)
          if (identical(args[1L], "list")) {
            list(status = 0L, output = c("# packages in environment:", "# Name Version Build Channel"))
          } else {
            repaired_empty <<- TRUE
            list(status = 0L, output = "installed all")
          }
        },
        dir_exists_fn = function(p) TRUE,
        is_executable_fn = function(p) {
          if (identical(p, conda_info$mamba_bin)) return(TRUE)
          isTRUE(repaired_empty)
        }
      )
    ),
    "partial or interrupted Conda environment"
  )
  expect_true(res_empty$ok)
  expect_identical(res_empty$status, "updated")
  expect_identical(res_empty$installed, tools)
  expect_length(res_empty$already_installed, 0L)
  expect_false("--force-reinstall" %in% calls_empty[[2L]]$args)
  expect_identical(
    calls_empty[[2L]]$args,
    c(
      "install", "-y", "-p", env_path,
      "--override-channels", "-c", "conda-forge", "-c", "bioconda",
      tools
    )
  )

  # 3. Mixed: conda list has samtools & bwa, samtools binary is missing on disk, and 3 others missing from list & disk
  repaired_mix <- FALSE
  calls_mix <- list()
  expect_warning(
    res_mix <- suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) {
          calls_mix[[length(calls_mix) + 1L]] <<- list(command = command, args = args)
          if (identical(args[1L], "list")) {
            list(status = 0L, output = c("samtools 1.20 h0 bioconda", "bwa 0.7.18 h1 bioconda"))
          } else {
            repaired_mix <<- TRUE
            list(status = 0L, output = "repaired mix")
          }
        },
        dir_exists_fn = function(p) TRUE,
        is_executable_fn = function(p) {
          if (identical(p, conda_info$mamba_bin)) return(TRUE)
          if (isTRUE(repaired_mix)) return(TRUE)
          identical(basename(p), "bwa")
        }
      )
    ),
    "partial or interrupted Conda environment"
  )
  expect_true(res_mix$ok)
  expect_identical(res_mix$already_installed, "bwa")
  expect_identical(res_mix$installed, c("hisat2", "samtools", "bowtie2", "wget"))
  expect_true("--force-reinstall" %in% calls_mix[[2L]]$args)

  # 4. Corrupted env where `conda list` fails -> stop() includes actionable rm -rf cleanup command
  err_list <- expect_error(
    suppressMessages(
      setup_conda_env(
        conda_info = conda_info,
        env_name = "biol4315",
        tools = tools,
        runner = function(command, args, env) {
          list(status = 1L, output = "CondaValueError: corrupted prefix")
        },
        dir_exists_fn = function(p) TRUE,
        is_executable_fn = function(p) TRUE
      )
    ),
    "exit status 1",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err_list),
    paste0("rm -rf ", shQuote(env_path, type = "sh")),
    fixed = TRUE
  )
  expect_match(conditionMessage(err_list), "conda_whats_installed()", fixed = TRUE)

  # 5. Post-repair verification still finds missing binary -> stop() includes missing tool & rm -rf command
  err_post <- expect_error(
    expect_warning(
      suppressMessages(
        setup_conda_env(
          conda_info = conda_info,
          env_name = "biol4315",
          tools = tools,
          runner = function(command, args, env) {
            if (identical(args[1L], "list")) {
              list(status = 0L, output = paste(tools, "1.0 h0 bioconda"))
            } else {
              list(status = 0L, output = "still missing")
            }
          },
          dir_exists_fn = function(p) TRUE,
          is_executable_fn = function(p) !identical(basename(p), "hisat2")
        )
      ),
      "partial or interrupted Conda environment"
    ),
    "hisat2",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err_post),
    paste0("rm -rf ", shQuote(env_path, type = "sh")),
    fixed = TRUE
  )
})
