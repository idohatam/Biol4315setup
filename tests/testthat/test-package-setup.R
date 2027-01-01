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
  withr::local_envvar(BIOL4315_COMPGENOMRDATA_URL = "")

  pkgs <- course_r_packages()
  expect_length(pkgs$cran, 10L)
  expect_length(pkgs$bioconductor, 17L)
  expect_identical(pkgs$github_repo, "compgenomr/compGenomRData")
  expect_identical(pkgs$github_pkg, "compGenomRData")
  expect_identical(
    pkgs$github_url,
    "https://github.com/compgenomr/compGenomRData/archive/24484cb77631e1123ead6c329b9d62c160e600c6.tar.gz"
  )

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
  seen_gh_url <- NULL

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
      github_install_fn = function(url) {
        events <<- c(events, "github_install")
        seen_gh_url <<- url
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
  expect_identical(seen_gh_url, pkgs$github_url)
  expect_identical(seen_cran_repos[["CRAN"]], "https://p3m.dev/cran/__linux__/noble/latest")
  expect_identical(seen_cran_repos[["extra"]], "https://extra.example")
  expect_true(grepl("^R/", seen_cran_ua))
  expect_gte(seen_cran_timeout, 600)
  expect_identical(seen_cran_timeout, 1800)
  expect_identical(seen_bioc_mirror, "https://p3m.dev/bioconductor/__linux__/noble/latest")
  expect_length(res_p3m$all_failed, 0L)

  # 2. Ubuntu p3m.dev probe fails -> emits visible fallback warnings, falls back to cloud.r-project.org and leaves BioC_mirror NULL
  installed_state2 <- character()
  fallback_repos <- NULL
  fallback_bioc_mirror <- "sentinel"
  fallback_warnings <- character()
  withCallingHandlers(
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
        github_install_fn = function(url) {
          installed_state2 <<- union(installed_state2, "compGenomRData")
        },
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_release,
        probe_url_fn = function(url, user_agent) FALSE,
        bioc_version_fn = function() "3.22"
      )
    ),
    warning = function(w) {
      fallback_warnings <<- c(fallback_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(fallback_repos[["CRAN"]], "https://cloud.r-project.org")
  expect_null(fallback_bioc_mirror)
  expect_length(fallback_warnings, 2L)
  expect_match(fallback_warnings[1L], "p3m\\.dev.*binary CRAN.*noble.*cloud\\.r-project\\.org")
  expect_match(fallback_warnings[2L], "p3m\\.dev.*binary Bioconductor.*noble.*3\\.22")

  # 3. Custom CRAN mirror is preserved without clobbering (no CRAN probe or CRAN fallback warning)
  withr::local_options(list(
    repos = c(CRAN = "https://custom.mirror.example", extra = "https://extra.example"),
    BioC_mirror = "https://custom.bioc.example"
  ))
  installed_state3 <- character()
  custom_repos_seen <- NULL
  probed_cran <- FALSE
  probed_bioc <- FALSE
  expect_no_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() installed_state3,
        cran_install_fn = function(p) {
          custom_repos_seen <<- getOption("repos")
          installed_state3 <<- union(installed_state3, p)
        },
        bioc_install_fn = function(p) installed_state3 <<- union(installed_state3, p),
        github_install_fn = function(url) installed_state3 <<- union(installed_state3, "compGenomRData"),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_release,
        probe_url_fn = function(url, user_agent) {
          if (grepl("/cran/", url, fixed = TRUE)) probed_cran <<- TRUE
          if (grepl("/bioconductor/", url, fixed = TRUE)) probed_bioc <<- TRUE
          FALSE
        },
        bioc_version_fn = function() "3.22"
      )
    )
  )
  expect_false(probed_cran)
  expect_false(probed_bioc)
  expect_identical(custom_repos_seen[["CRAN"]], "https://custom.mirror.example")
  expect_identical(custom_repos_seen[["extra"]], "https://extra.example")
})

test_that("package_setup default callbacks enforce non-interactive BiocManager and direct CDN remotes::install_url", {
  withr::local_envvar(BIOL4315_COMPGENOMRDATA_URL = "")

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
    install_url = function(url, upgrade = "default", build = TRUE, ...) {
      gh_call <<- list(url = url, upgrade = upgrade, build = build)
      installed_state <<- union(installed_state, "compGenomRData")
    },
    install_github = function(...) stop("remotes::install_github must never be called"),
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
  expect_identical(gh_call$url, pkgs$github_url)
  expect_identical(gh_call$upgrade, "never")
  expect_identical(gh_call$build, FALSE)
})

test_that("resolve_compgenomrdata_url and package_setup honor BIOL4315_COMPGENOMRDATA_URL overrides", {
  pkgs <- course_r_packages()
  default_url <- pkgs$github_url

  # Unset, empty, and whitespace-only fall back to default pinned CDN URL
  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = NA), {
    res <- resolve_compgenomrdata_url()
    expect_identical(res$url, default_url)
    expect_false(res$is_override)
    expect_identical(res$raw_override, NA_character_)
  })

  for (blank in c("", "   ", "\t\n ")) {
    withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = blank), {
      res <- resolve_compgenomrdata_url()
      expect_identical(res$url, default_url)
      expect_false(res$is_override)
      expect_identical(res$raw_override, NA_character_)
    })
  }

  # Remote mirror and file:// URLs are preserved verbatim after trimming
  remote_mirror <- "https://lab-mirror.example.org/tarballs/compGenomRData.tar.gz"
  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = paste0("  ", remote_mirror, "  ")), {
    res <- resolve_compgenomrdata_url()
    expect_identical(res$url, remote_mirror)
    expect_true(res$is_override)
    expect_identical(res$raw_override, remote_mirror)
  })

  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = "file:///opt/lab/compGenomRData.tar.gz"), {
    res <- resolve_compgenomrdata_url()
    expect_identical(res$url, "file:///opt/lab/compGenomRData.tar.gz")
    expect_true(res$is_override)
  })

  # Local filesystem path is expanded and converted to file:///... URL
  tmp_dir <- withr::local_tempdir()
  local_tarball <- file.path(tmp_dir, "compGenomRData.tar.gz")
  writeLines("stub tarball", local_tarball)
  expected_norm <- normalizePath(local_tarball, winslash = "/", mustWork = FALSE)
  expected_file_url <- paste0("file://", if (!startsWith(expected_norm, "/")) "/", expected_norm)

  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = local_tarball), {
    res <- resolve_compgenomrdata_url()
    expect_identical(res$url, expected_file_url)
    expect_true(res$is_override)
    expect_true(startsWith(res$url, "file:///"))
  })

  # Tilde path expansion also normalizes cleanly to file:///...
  withr::with_envvar(c(HOME = tmp_dir, R_USER = tmp_dir, BIOL4315_COMPGENOMRDATA_URL = "~/compGenomRData.tar.gz"), {
    res_tilde <- resolve_compgenomrdata_url()
    expected_tilde_norm <- normalizePath(path.expand("~/compGenomRData.tar.gz"), winslash = "/", mustWork = FALSE)
    expected_tilde_url <- paste0("file://", if (!startsWith(expected_tilde_norm, "/")) "/", expected_tilde_norm)
    expect_identical(res_tilde$url, expected_tilde_url)
    expect_true(startsWith(res_tilde$url, "file:///"))
    expect_false(grepl("~", res_tilde$url, fixed = TRUE))
    if (.Platform$OS.type == "unix") {
      expect_identical(res_tilde$url, expected_file_url)
    }
    expect_true(res_tilde$is_override)
  })

  # End-to-end package_setup() with remote override emits override message and calls remotes::install_url()
  installed_remote <- c(pkgs$cran, pkgs$bioconductor)
  seen_remote <- NULL
  local_mocked_bindings(
    install_url = function(url, upgrade = "default", build = TRUE, ...) {
      seen_remote <<- list(url = url, upgrade = upgrade, build = build)
      installed_remote <<- union(installed_remote, "compGenomRData")
    },
    install_github = function(...) stop("remotes::install_github must never be called"),
    .package = "remotes"
  )

  msgs_remote <- character()
  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = remote_mirror), {
    res_remote <- withCallingHandlers(
      package_setup(
        installed_fn = function() installed_remote,
        cran_install_fn = function(p) stop("CRAN must not run"),
        bioc_install_fn = function(p) stop("Bioconductor must not run"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE
      ),
      message = function(m) {
        msgs_remote <<- c(msgs_remote, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  })
  expect_true(res_remote$ok)
  expect_identical(seen_remote$url, remote_mirror)
  expect_identical(seen_remote$upgrade, "never")
  expect_identical(seen_remote$build, FALSE)
  expect_true(any(grepl("BIOL4315_COMPGENOMRDATA_URL", msgs_remote, fixed = TRUE)))
  expect_true(any(grepl(remote_mirror, msgs_remote, fixed = TRUE)))

  # End-to-end package_setup() with local path override converts to file:///... and emits override message
  installed_local <- c(pkgs$cran, pkgs$bioconductor)
  seen_local <- NULL
  local_mocked_bindings(
    install_url = function(url, upgrade = "default", build = TRUE, ...) {
      seen_local <<- list(url = url, upgrade = upgrade, build = build)
      installed_local <<- union(installed_local, "compGenomRData")
    },
    install_github = function(...) stop("remotes::install_github must never be called"),
    .package = "remotes"
  )

  msgs_local <- character()
  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = local_tarball), {
    res_local <- withCallingHandlers(
      package_setup(
        installed_fn = function() installed_local,
        cran_install_fn = function(p) stop("CRAN must not run"),
        bioc_install_fn = function(p) stop("Bioconductor must not run"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE
      ),
      message = function(m) {
        msgs_local <<- c(msgs_local, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  })
  expect_true(res_local$ok)
  expect_identical(seen_local$url, expected_file_url)
  expect_identical(seen_local$upgrade, "never")
  expect_identical(seen_local$build, FALSE)
  expect_true(any(grepl("BIOL4315_COMPGENOMRDATA_URL", msgs_local, fixed = TRUE)))
  expect_true(any(grepl(expected_file_url, msgs_local, fixed = TRUE)))

  # Whitespace-only env var falls back cleanly to default pinned CDN URL with no override message
  installed_blank <- c(pkgs$cran, pkgs$bioconductor)
  seen_blank <- NULL
  local_mocked_bindings(
    install_url = function(url, upgrade = "default", build = TRUE, ...) {
      seen_blank <<- list(url = url, upgrade = upgrade, build = build)
      installed_blank <<- union(installed_blank, "compGenomRData")
    },
    install_github = function(...) stop("remotes::install_github must never be called"),
    .package = "remotes"
  )

  msgs_blank <- character()
  withr::with_envvar(c(BIOL4315_COMPGENOMRDATA_URL = "   "), {
    res_blank <- withCallingHandlers(
      package_setup(
        installed_fn = function() installed_blank,
        cran_install_fn = function(p) stop("CRAN must not run"),
        bioc_install_fn = function(p) stop("Bioconductor must not run"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE
      ),
      message = function(m) {
        msgs_blank <<- c(msgs_blank, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  })
  expect_true(res_blank$ok)
  expect_identical(seen_blank$url, default_url)
  expect_false(any(grepl("BIOL4315_COMPGENOMRDATA_URL", msgs_blank, fixed = TRUE)))
})

test_that("p3m.dev fallback warnings fire only on Ubuntu probe failure and never on non-Ubuntu/custom/no-op runs", {
  withr::local_envvar(BIOL4315_COMPGENOMRDATA_URL = "")
  withr::local_options(list(repos = c(CRAN = "@CRAN@"), BioC_mirror = NULL))

  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)

  os_ubuntu <- withr::local_tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), os_ubuntu)

  os_debian <- withr::local_tempfile()
  writeLines(c("ID=debian", "VERSION_CODENAME=bookworm"), os_debian)

  # 1. Ubuntu CRAN-only probe failure warns once (CRAN), Bioconductor skipped because installed
  state_cran_only <- c(pkgs$cran[-1L], pkgs$bioconductor, pkgs$github_pkg)
  expect_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() state_cran_only,
        cran_install_fn = function(p) state_cran_only <<- union(state_cran_only, p),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_ubuntu,
        probe_url_fn = function(url, user_agent) FALSE,
        bioc_version_fn = function() "3.22"
      )
    ),
    "p3m\\.dev.*binary CRAN.*noble.*cloud\\.r-project\\.org"
  )

  # 2. Ubuntu Bioconductor-only probe failure (CRAN probe succeeds, BioC probe fails) warns once (Bioc)
  state_bioc_only <- c(pkgs$cran, pkgs$bioconductor[-1L], pkgs$github_pkg)
  expect_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() state_bioc_only,
        bioc_install_fn = function(p) state_bioc_only <<- union(state_bioc_only, p),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_ubuntu,
        probe_url_fn = function(url, user_agent) grepl("/cran/", url, fixed = TRUE),
        bioc_version_fn = function() "3.22"
      )
    ),
    "p3m\\.dev.*binary Bioconductor.*noble.*3\\.22"
  )

  # 3. Non-Ubuntu Linux (Debian) -> zero p3m.dev warnings
  state_deb <- pkgs$bioconductor
  expect_no_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() state_deb,
        cran_install_fn = function(p) state_deb <<- union(state_deb, p),
        bioc_install_fn = function(p) state_deb <<- union(state_deb, p),
        github_install_fn = function(url) state_deb <<- union(state_deb, "compGenomRData"),
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_debian,
        probe_url_fn = function(url, user_agent) FALSE,
        bioc_version_fn = function() "3.22"
      )
    )
  )

  # 4. macOS -> zero p3m.dev warnings
  state_mac <- character()
  expect_no_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() state_mac,
        cran_install_fn = function(p) state_mac <<- union(state_mac, p),
        bioc_install_fn = function(p) state_mac <<- union(state_mac, p),
        github_install_fn = function(url) state_mac <<- union(state_mac, "compGenomRData"),
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE,
        bioc_version_fn = function() "3.22"
      )
    )
  )

  # 5. All packages already installed on Ubuntu -> zero probes, zero warnings
  expect_no_warning(
    suppressMessages(
      package_setup(
        installed_fn = function() all_pkgs,
        sysname = "Linux",
        machine = "x86_64",
        os_release_path = os_ubuntu,
        probe_url_fn = function(url, user_agent) stop("probe must not run when all installed"),
        bioc_version_fn = function() "3.22"
      )
    )
  )
})

test_that("package_setup reports partial failures with Linux apt-get hint and restores all 7 options", {
  withr::local_envvar(BIOL4315_COMPGENOMRDATA_URL = "")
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
        github_install_fn = function(url) invisible(NULL),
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
