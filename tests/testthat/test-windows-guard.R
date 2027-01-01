test_that("assert_supported_os stops with WSL2 Ubuntu instructions on native Windows", {
  err_sysname <- expect_error(
    assert_supported_os(sysname = "Windows"),
    regexp = "native Windows R"
  )
  msg <- conditionMessage(err_sysname)
  expect_match(msg, "WSL2")
  expect_match(msg, "Ubuntu")
  expect_match(msg, "wsl --install", fixed = TRUE)
  expect_null(conditionCall(err_sysname))

  err_os_type <- expect_error(
    assert_supported_os(sysname = "Linux", os_type = "windows"),
    regexp = "native Windows R"
  )
  expect_match(conditionMessage(err_os_type), "wsl --install", fixed = TRUE)
})

test_that("assert_supported_os succeeds silently on Darwin and Linux", {
  expect_no_warning(
    expect_no_message(
      res_mac <- assert_supported_os(sysname = "Darwin", os_type = "unix")
    )
  )
  expect_true(res_mac)

  expect_no_warning(
    expect_no_message(
      res_linux <- assert_supported_os(sysname = "Linux", os_type = "unix")
    )
  )
  expect_true(res_linux)
})

test_that("resolve_platform triggers native-Windows guard immediately", {
  err <- expect_error(
    resolve_platform(sysname = "Windows", machine = "x86_64"),
    regexp = "native Windows R"
  )
  expect_match(conditionMessage(err), "WSL2")
  expect_match(conditionMessage(err), "wsl --install", fixed = TRUE)
})

test_that("conda_whats_installed fails fast on native Windows with zero downstream side effects", {
  real_assert <- assert_supported_os
  downstream_calls <- character()
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "should-not-exist-conda")
  fake_renviron <- file.path(tmp_dir, "should-not-exist.Renviron")

  local_mocked_bindings(
    assert_supported_os = function(...) {
      real_assert(sysname = "Windows")
    },
    resolve_platform = function(...) {
      downstream_calls <<- c(downstream_calls, "resolve_platform")
      stop("resolve_platform should not be called")
    },
    run_preflight_checks = function(...) {
      downstream_calls <<- c(downstream_calls, "run_preflight_checks")
      stop("run_preflight_checks should not be called")
    },
    find_conda_prefix = function(...) {
      downstream_calls <<- c(downstream_calls, "find_conda_prefix")
      stop("find_conda_prefix should not be called")
    },
    install_miniforge = function(...) {
      downstream_calls <<- c(downstream_calls, "install_miniforge")
      stop("install_miniforge should not be called")
    },
    setup_conda_env = function(...) {
      downstream_calls <<- c(downstream_calls, "setup_conda_env")
      stop("setup_conda_env should not be called")
    },
    configure_env_path = function(...) {
      downstream_calls <<- c(downstream_calls, "configure_env_path")
      stop("configure_env_path should not be called")
    },
    update_renviron_path = function(...) {
      downstream_calls <<- c(downstream_calls, "update_renviron_path")
      stop("update_renviron_path should not be called")
    },
    init_conda_shell = function(...) {
      downstream_calls <<- c(downstream_calls, "init_conda_shell")
      stop("init_conda_shell should not be called")
    },
    package_setup = function(...) {
      downstream_calls <<- c(downstream_calls, "package_setup")
      stop("package_setup should not be called")
    }
  )

  err <- expect_error(
    conda_whats_installed(
      prefix = fake_prefix,
      renviron_path = fake_renviron,
      update_shell_rc = FALSE
    ),
    regexp = "native Windows R"
  )
  expect_match(conditionMessage(err), "WSL2")
  expect_match(conditionMessage(err), "Ubuntu")
  expect_match(conditionMessage(err), "wsl --install", fixed = TRUE)

  expect_length(downstream_calls, 0L)
  expect_false(dir.exists(fake_prefix))
  expect_false(file.exists(fake_renviron))
})
