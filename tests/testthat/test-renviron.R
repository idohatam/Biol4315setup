test_that("resolve_renviron_path prioritizes explicit path, R_ENVIRON_USER, then ~/.Renviron", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  explicit_path <- file.path(tmp_dir, "explicit.Renviron")
  env_path <- file.path(tmp_dir, "env_user.Renviron")

  withr::local_envvar(R_ENVIRON_USER = env_path)
  expect_identical(resolve_renviron_path(explicit_path), path.expand(explicit_path))
  expect_identical(resolve_renviron_path(NULL), path.expand(env_path))

  withr::local_envvar(R_ENVIRON_USER = "")
  expect_identical(resolve_renviron_path(NULL), path.expand("~/.Renviron"))

  expect_error(
    resolve_renviron_path(""),
    "single non-empty character string",
    fixed = TRUE
  )
  expect_error(
    resolve_renviron_path(NA_character_),
    "single non-empty character string",
    fixed = TRUE
  )
})

test_that("update_renviron_path creates, updates, quotes spaces, and uses OS-aware ordering", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  env_bin_spaces <- "/mnt/c/Program Files/conda/envs/biol4315/bin"
  condabin_spaces <- "/mnt/c/Program Files/conda/condabin"

  # Create new file in a non-existent nested directory on Darwin (prepend)
  new_target <- file.path(tmp_dir, "nested", "darwin.Renviron")
  res_mac <- update_renviron_path(
    env_bin = env_bin_spaces,
    condabin = condabin_spaces,
    renviron_path = new_target,
    sysname = "Darwin"
  )
  expect_true(res_mac$ok)
  expect_true(res_mac$updated)
  expect_true(file.exists(new_target))
  expect_identical(
    res_mac$path_line,
    paste0(
      'PATH="', env_bin_spaces, ":", condabin_spaces,
      ':${PATH:-/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin}"'
    )
  )

  raw_mac <- readBin(new_target, what = "raw", n = file.info(new_target)$size)
  expect_identical(raw_mac[length(raw_mac)], charToRaw("\n"))
  text_mac <- rawToChar(raw_mac)
  expect_false(grepl("LD_LIBRARY_PATH", text_mac, fixed = TRUE))

  # Update existing file with unrelated vars and NO trailing newline on Linux (append)
  linux_target <- file.path(tmp_dir, "linux.Renviron")
  initial_content <- "GITHUB_PAT=ghp_example_token\nR_LIBS_USER=/tmp/custom_rlib"
  writeBin(charToRaw(initial_content), con = linux_target)

  res_linux <- update_renviron_path(
    env_bin = env_bin_spaces,
    condabin = condabin_spaces,
    renviron_path = linux_target,
    sysname = "Linux"
  )
  expect_true(res_linux$ok)
  expect_true(res_linux$updated)
  expect_identical(
    res_linux$path_line,
    paste0(
      'PATH="${PATH:-/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin}:',
      env_bin_spaces, ":", condabin_spaces, '"'
    )
  )

  raw_linux <- readBin(linux_target, what = "raw", n = file.info(linux_target)$size)
  expect_identical(raw_linux[length(raw_linux)], charToRaw("\n"))
  lines_linux <- readLines(linux_target, warn = FALSE)
  expect_identical(lines_linux[1L], "GITHUB_PAT=ghp_example_token")
  expect_identical(lines_linux[2L], "R_LIBS_USER=/tmp/custom_rlib")
  expect_identical(lines_linux[3L], "# >>> Biol4315setup initialize >>>")
  expect_identical(lines_linux[4L], res_linux$path_line)
  expect_identical(lines_linux[5L], "# <<< Biol4315setup initialize <<<")
  expect_false(any(grepl("LD_LIBRARY_PATH", lines_linux, fixed = TRUE)))

  expect_error(
    format_renviron_path_line(env_bin_spaces, condabin_spaces, sysname = "Windows"),
    "Unsupported operating system",
    fixed = TRUE
  )
})

test_that("update_renviron_path is strictly idempotent and updates blocks in-place", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  target <- file.path(tmp_dir, "idempotent.Renviron")
  writeLines(
    c(
      "FOO=bar",
      "# >>> Biol4315setup initialize >>>",
      'PATH="/old/env/bin:/old/condabin:${PATH:-/usr/bin}"',
      "# <<< Biol4315setup initialize <<<",
      "BAZ=qux"
    ),
    target
  )

  env_bin <- "/tmp/biol4315/envs/biol4315/bin"
  condabin <- "/tmp/biol4315/condabin"

  run1 <- update_renviron_path(env_bin, condabin, renviron_path = target, sysname = "Linux")
  expect_true(run1$ok)
  expect_true(run1$updated)
  bytes1 <- readBin(target, what = "raw", n = file.info(target)$size)

  run2 <- update_renviron_path(env_bin, condabin, renviron_path = target, sysname = "Linux")
  expect_true(run2$ok)
  expect_false(run2$updated)
  bytes2 <- readBin(target, what = "raw", n = file.info(target)$size)
  expect_identical(bytes2, bytes1)

  run3 <- update_renviron_path(env_bin, condabin, renviron_path = target, sysname = "Linux")
  expect_true(run3$ok)
  expect_false(run3$updated)
  bytes3 <- readBin(target, what = "raw", n = file.info(target)$size)
  expect_identical(bytes3, bytes1)

  lines <- readLines(target, warn = FALSE)
  expect_identical(sum(lines == "# >>> Biol4315setup initialize >>>"), 1L)
  expect_identical(sum(lines == "# <<< Biol4315setup initialize <<<"), 1L)
  expect_identical(lines[1L], "FOO=bar")
  expect_identical(lines[length(lines)], "BAZ=qux")
})

test_that("update_session_path deduplicates entries and respects OS-aware prepend vs append", {
  env_bin <- "/opt/mf/envs/biol4315/bin"
  condabin <- "/opt/mf/condabin"

  withr::local_envvar(PATH = paste("/usr/bin", env_bin, "/bin", "/usr/bin", sep = ":"))
  mac_path <- update_session_path(env_bin, condabin, sysname = "Darwin")
  expect_identical(
    mac_path,
    paste(env_bin, condabin, "/usr/bin", "/bin", sep = ":")
  )
  expect_identical(Sys.getenv("PATH"), mac_path)

  withr::local_envvar(PATH = paste("/usr/bin", "/bin", condabin, sep = ":"))
  linux_path <- update_session_path(env_bin, condabin, sysname = "Linux")
  expect_identical(
    linux_path,
    paste("/usr/bin", "/bin", condabin, env_bin, sep = ":")
  )
  expect_identical(Sys.getenv("PATH"), linux_path)

  withr::local_envvar(PATH = "")
  empty_path <- update_session_path(env_bin, condabin, sysname = "Linux")
  expect_identical(empty_path, paste(env_bin, condabin, sep = ":"))

  expect_error(
    update_session_path(env_bin, condabin, sysname = "Windows"),
    "Unsupported operating system",
    fixed = TRUE
  )
})

test_that("verify_tools_on_path enforces env_bin for bio tools and checks wget existence", {
  env_bin <- "/tmp/fake-conda/envs/biol4315/bin"
  tools <- course_conda_tools()

  # All tools resolve inside env_bin
  all_in_env <- verify_tools_on_path(
    env_bin = env_bin,
    tools = tools,
    which_fn = function(tool) file.path(env_bin, tool),
    file_exists_fn = function(p) TRUE
  )
  expect_true(all_in_env$ok)
  expect_length(all_in_env$missing, 0L)
  expect_length(all_in_env$outside_env, 0L)
  expect_true(all_in_env$wget_in_env)

  # Bio tool shadowed outside env_bin emits warning
  expect_warning(
    shadowed <- verify_tools_on_path(
      env_bin = env_bin,
      tools = tools,
      which_fn = function(tool) {
        if (identical(tool, "samtools")) "/usr/local/bin/samtools" else file.path(env_bin, tool)
      },
      file_exists_fn = function(p) TRUE
    ),
    "resolved on PATH outside"
  )
  expect_true(shadowed$ok)
  expect_identical(shadowed$outside_env, "samtools")

  # Linux/WSL2: system /usr/bin/wget resolves, and <env_bin>/wget exists -> ok & silent
  expect_no_warning(
    sys_wget_ok <- verify_tools_on_path(
      env_bin = env_bin,
      tools = tools,
      which_fn = function(tool) {
        if (identical(tool, "wget")) "/usr/bin/wget" else file.path(env_bin, tool)
      },
      file_exists_fn = function(p) identical(p, file.path(env_bin, "wget"))
    )
  )
  expect_true(sys_wget_ok$ok)
  expect_true(sys_wget_ok$wget_in_env)
  expect_length(sys_wget_ok$outside_env, 0L)

  # System /usr/bin/wget resolves, but <env_bin>/wget is missing -> fails
  sys_wget_missing <- verify_tools_on_path(
    env_bin = env_bin,
    tools = tools,
    which_fn = function(tool) {
      if (identical(tool, "wget")) "/usr/bin/wget" else file.path(env_bin, tool)
    },
    file_exists_fn = function(p) FALSE
  )
  expect_false(sys_wget_missing$ok)
  expect_false(sys_wget_missing$wget_in_env)
  expect_identical(sys_wget_missing$missing, "wget")

  # Missing bio tool on PATH -> fails
  missing_bwa <- verify_tools_on_path(
    env_bin = env_bin,
    tools = tools,
    which_fn = function(tool) {
      if (identical(tool, "bwa")) "" else file.path(env_bin, tool)
    },
    file_exists_fn = function(p) TRUE
  )
  expect_false(missing_bwa$ok)
  expect_identical(missing_bwa$missing, "bwa")
})
