test_that("detect_ubuntu_codename parses os-release variants and returns NA_character_ otherwise", {
  f_unquoted <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), f_unquoted)
  expect_identical(detect_ubuntu_codename(f_unquoted), "noble")

  f_double <- withr::local_tempfile()
  writeLines(c('ID="ubuntu"', 'VERSION_CODENAME="jammy"'), f_double)
  expect_identical(detect_ubuntu_codename(f_double), "jammy")

  f_single <- withr::local_tempfile()
  writeLines(c("ID='Ubuntu'", "VERSION_CODENAME='Resolute'"), f_single)
  expect_identical(detect_ubuntu_codename(f_single), "resolute")

  f_debian <- withr::local_tempfile()
  writeLines(c("ID=debian", "VERSION_CODENAME=bookworm"), f_debian)
  expect_identical(detect_ubuntu_codename(f_debian), NA_character_)

  f_fedora <- withr::local_tempfile()
  writeLines(c("ID=fedora", "VERSION_ID=41"), f_fedora)
  expect_identical(detect_ubuntu_codename(f_fedora), NA_character_)

  f_missing_codename <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME="), f_missing_codename)
  expect_identical(detect_ubuntu_codename(f_missing_codename), NA_character_)

  expect_identical(
    detect_ubuntu_codename(file.path(withr::local_tempdir(), "does-not-exist")),
    NA_character_
  )
})

test_that("is_p3m_supported_ubuntu checks supported Ubuntu codenames and architectures", {
  expect_true(is_p3m_supported_ubuntu("noble", "x86_64"))
  expect_true(is_p3m_supported_ubuntu("noble", "aarch64"))
  expect_true(is_p3m_supported_ubuntu("noble", "arm64"))

  expect_true(is_p3m_supported_ubuntu("resolute", "x86_64"))
  expect_true(is_p3m_supported_ubuntu("resolute", "aarch64"))
  expect_true(is_p3m_supported_ubuntu("resolute", "arm64"))

  expect_true(is_p3m_supported_ubuntu("jammy", "x86_64"))
  expect_false(is_p3m_supported_ubuntu("jammy", "aarch64"))
  expect_false(is_p3m_supported_ubuntu("jammy", "arm64"))

  expect_false(is_p3m_supported_ubuntu("focal", "x86_64"))
  expect_false(is_p3m_supported_ubuntu(NA_character_, "x86_64"))
  expect_false(is_p3m_supported_ubuntu("", "x86_64"))
})

test_that("probe_http_head handles curl package path and invalid URLs offline", {
  ua <- "R/4.6.2 R (4.6.2 aarch64-apple-darwin23 aarch64 darwin23)"
  expect_false(probe_http_head("", user_agent = ua, use_curl_pkg = TRUE))
  expect_false(probe_http_head(NA_character_, user_agent = ua, use_curl_pkg = TRUE))

  captured_handle <- NULL
  captured_url <- NULL
  local_mocked_bindings(
    new_handle = function(...) {
      captured_handle <<- list(...)
      structure(list(), class = "curl_handle")
    },
    curl_fetch_memory = function(url, handle) {
      captured_url <<- url
      list(status_code = 200L)
    },
    .package = "curl"
  )

  expect_true(
    probe_http_head(
      url = "https://p3m.dev/cran/__linux__/noble/latest/src/contrib/PACKAGES",
      user_agent = ua,
      timeout = 5,
      use_curl_pkg = TRUE
    )
  )
  expect_identical(captured_url, "https://p3m.dev/cran/__linux__/noble/latest/src/contrib/PACKAGES")
  expect_identical(captured_handle$useragent, ua)
  expect_true(captured_handle$nobody)
  expect_true(captured_handle$followlocation)
  expect_identical(captured_handle$timeout, 5)

  local_mocked_bindings(
    curl_fetch_memory = function(url, handle) list(status_code = 404L),
    .package = "curl"
  )
  expect_false(probe_http_head("https://p3m.dev/missing", user_agent = ua, use_curl_pkg = TRUE))

  local_mocked_bindings(
    curl_fetch_memory = function(url, handle) stop("Operation timed out"),
    .package = "curl"
  )
  expect_false(probe_http_head("https://p3m.dev/timeout", user_agent = ua, use_curl_pkg = TRUE))
})

test_that("probe_http_head CLI fallback safely quotes User-Agent with spaces and parentheses", {
  skip_on_os("windows")

  ua <- "R/4.6.2 R (4.6.2 aarch64-apple-darwin23 aarch64 darwin23)"
  test_url <- "https://p3m.dev/cran/__linux__/noble/latest/src/contrib/PACKAGES"
  shim_dir <- withr::local_tempdir()
  args_log <- file.path(shim_dir, "curl-args.txt")
  curl_shim <- file.path(shim_dir, "curl")

  writeLines(
    c(
      "#!/bin/sh",
      'printf "%s\\n" "$@" > "$FAKE_CURL_LOG"',
      'exit "${FAKE_CURL_EXIT:-0}"'
    ),
    curl_shim
  )
  Sys.chmod(curl_shim, mode = "0755")

  withr::local_envvar(
    PATH = paste(shim_dir, Sys.getenv("PATH"), sep = ":"),
    FAKE_CURL_LOG = args_log,
    FAKE_CURL_EXIT = "0"
  )

  expect_true(
    probe_http_head(
      url = test_url,
      user_agent = ua,
      timeout = 5,
      use_curl_pkg = FALSE
    )
  )
  logged_args <- readLines(args_log, warn = FALSE)
  expect_identical(
    logged_args,
    c("-fsSLI", "--max-time", "5", "-A", ua, test_url)
  )

  withr::local_envvar(FAKE_CURL_EXIT = "22")
  expect_false(
    probe_http_head(url = test_url, user_agent = ua, timeout = 5, use_curl_pkg = FALSE)
  )

  withr::local_envvar(FAKE_CURL_EXIT = "28")
  expect_false(
    probe_http_head(url = test_url, user_agent = ua, timeout = 5, use_curl_pkg = FALSE)
  )

  # Missing curl on PATH returns FALSE with zero network calls (Unix-only; Win32 SearchPathW finds System32\curl.exe)
  withr::local_envvar(PATH = "")
  expect_false(probe_http_head("https://p3m.dev/no-curl", user_agent = ua, use_curl_pkg = FALSE))
})

test_that("cran_repo_needs_default and resolve_cran_repos preserve custom mirrors and extra repos", {
  expect_true(cran_repo_needs_default(NULL))
  expect_true(cran_repo_needs_default(character()))
  expect_true(cran_repo_needs_default(c(CRAN = "@CRAN@")))
  expect_true(cran_repo_needs_default(c(CRAN = "")))
  expect_true(cran_repo_needs_default(c(Biocsoft = "https://bioc.example")))
  expect_false(cran_repo_needs_default(c(CRAN = "https://mirror.example")))

  expect_identical(
    resolve_cran_repos(NULL, default_cran = "https://p3m.dev/cran/__linux__/noble/latest"),
    c(CRAN = "https://p3m.dev/cran/__linux__/noble/latest")
  )

  preserved <- resolve_cran_repos(
    c(CRAN = "https://custom.cran.example", extra = "https://extra.example"),
    default_cran = "https://p3m.dev/cran/__linux__/noble/latest"
  )
  expect_identical(
    preserved,
    c(CRAN = "https://custom.cran.example", extra = "https://extra.example")
  )

  replaced_placeholder <- resolve_cran_repos(
    c(CRAN = "@CRAN@", extra = "https://extra.example"),
    default_cran = "https://cloud.r-project.org"
  )
  expect_identical(
    replaced_placeholder,
    c(CRAN = "https://cloud.r-project.org", extra = "https://extra.example")
  )
})

test_that("package_setup runs missing-only installs in stage order with p3m.dev probes and fallback", {
  pkgs <- course_r_packages()
  expect_length(pkgs$cran, 10L)
  expect_length(pkgs$bioconductor, 17L)
  expect_identical(pkgs$github_repo, "compgenomr/compGenomRData")
  expect_identical(pkgs$github_pkg, "compGenomRData")

  os_release <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), os_release)

  # 1. Ubuntu p3m.dev probe succeeds: CRAN-first -> BioC_mirror probe -> Bioconductor -> GitHub
  withr::local_options(list(
    timeout = 60,
    repos = c(CRAN = "@CRAN@", extra = "https://extra.example"),
    BioC_mirror = NULL,
    HTTPUserAgent = "original-ua"
  ))

  installed_state <- c("vegan", "knitr", "DESeq2")
  events <- character()
  seen_cran_repos <- NULL
  seen_cran_ua <- NULL
  seen_cran_timeout <- NULL
  seen_bioc_mirror <- NULL
  seen_cran_pkgs <- NULL
  seen_bioc_pkgs <- NULL
  seen_gh_repo <- NULL

  res_p3m <- suppressMessages(
    package_setup(
      installed_fn = function() installed_state,
      cran_install_fn = function(p) {
        events <<- c(events, "cran_install")
        seen_cran_pkgs <<- p
        seen_cran_repos <<- getOption("repos")
        seen_cran_ua <<- getOption("HTTPUserAgent")
        seen_cran_timeout <<- getOption("timeout")
        installed_state <<- union(installed_state, p)
      },
      bioc_install_fn = function(p) {
        events <<- c(events, "bioc_install")
        seen_bioc_pkgs <<- p
        seen_bioc_mirror <<- getOption("BioC_mirror")
        installed_state <<- union(installed_state, p)
      },
      github_install_fn = function(repo) {
        events <<- c(events, "github_install")
        seen_gh_repo <<- repo
        installed_state <<- union(installed_state, "compGenomRData")
      },
      sysname = "Linux",
      machine = "x86_64",
      os_release_path = os_release,
      probe_url_fn = function(url, user_agent) {
        if (grepl("/cran/", url, fixed = TRUE)) {
          events <<- c(events, "probe_cran")
        } else if (grepl("/bioconductor/", url, fixed = TRUE)) {
          events <<- c(events, "probe_bioc")
        }
        TRUE
      },
      bioc_version_fn = function() "3.22"
    )
  )

  expect_true(res_p3m$ok)
  expect_identical(res_p3m$status, "installed")
  expect_identical(events, c("probe_cran", "cran_install", "probe_bioc", "bioc_install", "github_install"))
  expect_identical(seen_cran_pkgs, setdiff(pkgs$cran, c("vegan", "knitr")))
  expect_identical(seen_bioc_pkgs, setdiff(pkgs$bioconductor, "DESeq2"))
  expect_identical(seen_gh_repo, "compgenomr/compGenomRData")
  expect_identical(seen_cran_repos[["CRAN"]], "https://p3m.dev/cran/__linux__/noble/latest")
  expect_identical(seen_cran_repos[["extra"]], "https://extra.example")
  expect_true(grepl("^R/", seen_cran_ua))
  expect_gte(seen_cran_timeout, 600)
  expect_identical(seen_cran_timeout, 1800)
  expect_identical(seen_bioc_mirror, "https://p3m.dev/bioconductor/__linux__/noble/latest")
  expect_length(res_p3m$all_failed, 0L)

  # 2. Ubuntu p3m.dev probe fails -> falls back to cloud.r-project.org and leaves BioC_mirror NULL
  installed_state2 <- character()
  fallback_repos <- NULL
  fallback_bioc_mirror <- "sentinel"
  suppressMessages(
    package_setup(
      installed_fn = function() installed_state2,
      cran_install_fn = function(p) {
        fallback_repos <<- getOption("repos")
        installed_state2 <<- union(installed_state2, p)
      },
      bioc_install_fn = function(p) {
        fallback_bioc_mirror <<- getOption("BioC_mirror")
        installed_state2 <<- union(installed_state2, p)
      },
      github_install_fn = function(repo) {
        installed_state2 <<- union(installed_state2, "compGenomRData")
      },
      sysname = "Linux",
      machine = "x86_64",
      os_release_path = os_release,
      probe_url_fn = function(url, user_agent) FALSE,
      bioc_version_fn = function() "3.22"
    )
  )
  expect_identical(fallback_repos[["CRAN"]], "https://cloud.r-project.org")
  expect_null(fallback_bioc_mirror)

  # 3. Custom CRAN mirror is preserved without clobbering
  withr::local_options(list(repos = c(CRAN = "https://custom.mirror.example", extra = "https://extra.example")))
  installed_state3 <- character()
  custom_repos_seen <- NULL
  probed_cran <- FALSE
  suppressMessages(
    package_setup(
      installed_fn = function() installed_state3,
      cran_install_fn = function(p) {
        custom_repos_seen <<- getOption("repos")
        installed_state3 <<- union(installed_state3, p)
      },
      bioc_install_fn = function(p) installed_state3 <<- union(installed_state3, p),
      github_install_fn = function(repo) installed_state3 <<- union(installed_state3, "compGenomRData"),
      sysname = "Linux",
      machine = "x86_64",
      os_release_path = os_release,
      probe_url_fn = function(url, user_agent) {
        if (grepl("/cran/", url, fixed = TRUE)) probed_cran <<- TRUE
        FALSE
      },
      bioc_version_fn = function() "3.22"
    )
  )
  expect_false(probed_cran)
  expect_identical(custom_repos_seen[["CRAN"]], "https://custom.mirror.example")
  expect_identical(custom_repos_seen[["extra"]], "https://extra.example")
})

test_that("package_setup default callbacks enforce non-interactive BiocManager and remotes flags", {
  pkgs <- course_r_packages()
  installed_state <- c(pkgs$cran, pkgs$bioconductor[-1L])
  bioc_call <- NULL
  gh_call <- NULL

  local_mocked_bindings(
    install = function(pkgs = character(), update = TRUE, ask = TRUE, ...) {
      bioc_call <<- list(pkgs = pkgs, update = update, ask = ask)
      installed_state <<- union(installed_state, pkgs)
    },
    .package = "BiocManager"
  )
  local_mocked_bindings(
    install_github = function(repo, upgrade = "default", ...) {
      gh_call <<- list(repo = repo, upgrade = upgrade)
      installed_state <<- union(installed_state, "compGenomRData")
    },
    .package = "remotes"
  )

  res <- suppressMessages(
    package_setup(
      installed_fn = function() installed_state,
      cran_install_fn = function(p) stop("CRAN should already be installed"),
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE
    )
  )

  expect_true(res$ok)
  expect_identical(bioc_call$pkgs, pkgs$bioconductor[1L])
  expect_identical(bioc_call$update, FALSE)
  expect_identical(bioc_call$ask, FALSE)
  expect_identical(gh_call$repo, "compgenomr/compGenomRData")
  expect_identical(gh_call$upgrade, "never")
})

test_that("package_setup reports partial failures with Linux apt-get hint and restores all 7 options", {
  pkgs <- course_r_packages()
  orig_opts <- list(
    timeout = 77,
    install.packages.check.source = "yes",
    install.packages.compile.from.source = "interactive",
    update.packages.ask = TRUE,
    repos = c(CRAN = "@CRAN@"),
    BioC_mirror = NULL,
    HTTPUserAgent = "sentinel-agent/1.0"
  )
  withr::local_options(orig_opts)

  os_release <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), os_release)

  # Error inside installer -> warning + accurate failure report + apt-get hint on Linux
  expect_warning(
    res_linux_fail <- suppressMessages(
      package_setup(
        installed_fn = function() c(pkgs$cran[-1L], pkgs$bioconductor, pkgs$github_pkg),
        cran_install_fn = function(p) stop("compilation failed"),
        bioc_install_fn = function(p) invisible(NULL),
        github_install_fn = function(repo) invisible(NULL),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_release,
        probe_url_fn = function(url, user_agent) TRUE,
        bioc_version_fn = function() "3.22"
      )
    ),
    "compilation failed"
  )

  expect_false(res_linux_fail$ok)
  expect_identical(res_linux_fail$status, "partial_failure")
  expect_identical(res_linux_fail$failed$cran, pkgs$cran[1L])
  expect_identical(res_linux_fail$all_failed, pkgs$cran[1L])
  expect_match(res_linux_fail$message, "apt-get", fixed = TRUE)
  expect_match(res_linux_fail$message, "libcurl4-openssl-dev", fixed = TRUE)

  # All 7 global options restored after installer error
  for (opt_name in names(orig_opts)) {
    expect_identical(getOption(opt_name), orig_opts[[opt_name]], info = opt_name)
  }

  # macOS failure omits Ubuntu apt-get hint
  expect_warning(
    res_mac_fail <- suppressMessages(
      package_setup(
        installed_fn = function() c(pkgs$cran[-1L], pkgs$bioconductor, pkgs$github_pkg),
        cran_install_fn = function(p) stop("mac install error"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE
      )
    ),
    "mac install error"
  )
  expect_false(res_mac_fail$ok)
  expect_false(grepl("apt-get", res_mac_fail$message, fixed = TRUE))

  # Unhandled abort inside installed_fn still restores all 7 options via on.exit()
  expect_error(
    suppressMessages(
      package_setup(
        installed_fn = function() stop("abrupt failure"),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_release,
        probe_url_fn = function(url, user_agent) TRUE
      )
    ),
    "abrupt failure"
  )
  for (opt_name in names(orig_opts)) {
    expect_identical(getOption(opt_name), orig_opts[[opt_name]], info = opt_name)
  }

  # Existing timeout > 1800 is preserved rather than lowered
  withr::local_options(list(timeout = 2400))
  seen_timeout <- NULL
  suppressMessages(
    package_setup(
      installed_fn = function() {
        seen_timeout <<- getOption("timeout")
        c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)
      },
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE
    )
  )
  expect_identical(seen_timeout, 2400)
  expect_identical(getOption("timeout"), 2400)
})
