# ==============================================================================
# D11: Read-Only biol4315_doctor(), Step 1 Preflight Checks & Warning Capture
# ==============================================================================

test_that("preflight helper parsers handle df -Pk, dpkg-query -s, os-release, and nearest_existing_dir", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)

  # nearest_existing_dir walks up from non-existent nested prefix
  nested_missing <- file.path(tmp_dir, "does", "not", "exist", "miniforge3")
  expect_identical(nearest_existing_dir(nested_missing), tmp_dir)

  # parse_df_avail_gb handles macOS, GNU Linux, and space-containing filesystem labels
  df_mac <- c(
    "Filesystem   1024-blocks      Used Available Capacity  Mounted on",
    "/dev/disk3s5   239362496 180669368  38975624    83%    /System/Volumes/Data"
  )
  expect_equal(parse_df_avail_gb(df_mac), 38975624 / (1024 * 1024), tolerance = 1e-6)

  df_linux_low <- c(
    "Filesystem     1024-blocks      Used Available Capacity Mounted on",
    "/dev/sda1        10000000  8500000   1572864      85% /"
  )
  expect_equal(parse_df_avail_gb(df_linux_low), 1.5, tolerance = 1e-6)

  df_spaced_fs <- c(
    "Filesystem 1024-blocks Used Available Capacity Mounted on",
    "remote share   10000000 5000000 4194304 55% /mnt/share"
  )
  expect_equal(parse_df_avail_gb(df_spaced_fs), 4.0, tolerance = 1e-6)

  expect_true(is.na(parse_df_avail_gb(character())))
  expect_true(is.na(parse_df_avail_gb("Filesystem 1024-blocks Used Available Capacity Mounted on")))

  # parse_dpkg_query_installed extracts only 'install ok installed' stanzas
  dpkg_out <- c(
    "Package: libcurl4-openssl-dev",
    "Status: install ok installed",
    "Priority: optional",
    "",
    "Package: libssl-dev",
    "Status: deinstall ok config-files",
    "",
    "Package: libxml2-dev",
    "Status: install ok installed",
    "",
    "dpkg-query: package 'libgsl-dev' is not installed and no information is available"
  )
  expect_identical(
    parse_dpkg_query_installed(dpkg_out),
    c("libcurl4-openssl-dev", "libxml2-dev")
  )
  expect_identical(parse_dpkg_query_installed(character()), character())

  # is_debian_like_os inspects ID and ID_LIKE read-only
  f_ubuntu <- file.path(tmp_dir, "os-ubuntu")
  writeLines(c("ID=ubuntu", "ID_LIKE=debian", "VERSION_CODENAME=noble"), f_ubuntu)
  expect_true(is_debian_like_os(f_ubuntu))

  f_mint <- file.path(tmp_dir, "os-mint")
  writeLines(c("ID=linuxmint", 'ID_LIKE="ubuntu debian"'), f_mint)
  expect_true(is_debian_like_os(f_mint))

  f_fedora <- file.path(tmp_dir, "os-fedora")
  writeLines(c("ID=fedora", "VERSION_ID=41"), f_fedora)
  expect_false(is_debian_like_os(f_fedora))

  expect_false(is_debian_like_os(file.path(tmp_dir, "missing-os-release")))
})

test_that("run_preflight_checks detects all 5 conditions and stays platform-aware", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  os_ubuntu <- file.path(tmp_dir, "os-ubuntu")
  writeLines(c("ID=ubuntu", "ID_LIKE=debian", "VERSION_CODENAME=noble"), os_ubuntu)

  os_fedora <- file.path(tmp_dir, "os-fedora")
  writeLines(c("ID=fedora", "VERSION_ID=41"), os_fedora)

  all_apt_pkgs <- c(
    "libcurl4-openssl-dev", "libssl-dev", "libxml2-dev", "libgsl-dev",
    "libglpk-dev", "libfontconfig1-dev", "libharfbuzz-dev", "libfribidi-dev",
    "libcairo2-dev", "libgit2-dev", "libpng-dev", "libtiff-dev", "libjpeg-dev"
  )
  dpkg_all_ok <- unlist(lapply(all_apt_pkgs, function(p) {
    c(paste0("Package: ", p), "Status: install ok installed", "")
  }))

  # 1. R < 4.6 warning vs R >= 4.6 ok
  chk_r_old <- check_r_version_preflight(r_version = "4.3.3")
  expect_false(chk_r_old$ok)
  expect_identical(chk_r_old$status, "warn")
  expect_match(chk_r_old$warning, "4\\.3\\.3")
  expect_match(chk_r_old$warning, "4\\.6\\.0")
  expect_match(chk_r_old$warning, "README\\.md")

  chk_r_ok <- check_r_version_preflight(r_version = "4.6.1")
  expect_true(chk_r_ok$ok)
  expect_identical(chk_r_ok$status, "ok")
  expect_true(is.na(chk_r_ok$warning))

  # 2. Missing macOS Xcode CLT (Darwin only)
  chk_clt_miss <- check_macos_clt_preflight(
    sysname = "Darwin",
    runner = function(command, args, env) list(status = 2L, output = "xcode-select: error: unable to get active developer directory")
  )
  expect_false(chk_clt_miss$ok)
  expect_identical(chk_clt_miss$status, "warn")
  expect_match(chk_clt_miss$warning, "xcode-select --install", fixed = TRUE)

  chk_clt_ok <- check_macos_clt_preflight(
    sysname = "Darwin",
    runner = function(command, args, env) list(status = 0L, output = "/Library/Developer/CommandLineTools")
  )
  expect_true(chk_clt_ok$ok)
  expect_identical(chk_clt_ok$clt_path, "/Library/Developer/CommandLineTools")

  chk_clt_linux <- check_macos_clt_preflight(
    sysname = "Linux",
    runner = function(...) stop("xcode-select must not run on Linux")
  )
  expect_true(chk_clt_linux$ok)
  expect_identical(chk_clt_linux$status, "skipped")

  # 3. Missing Ubuntu/WSL2 apt toolchain & libraries (dpkg-query) + non-Debian ldconfig fallback
  chk_apt_miss <- check_linux_toolchain_preflight(
    sysname = "Linux",
    which_fn = function(x) {
      if (x %in% c("gcc", "make", "dpkg-query")) paste0("/usr/bin/", x) else ""
    },
    runner = function(command, args, env) {
      expect_identical(command, "dpkg-query")
      list(
        status = 1L,
        output = c(
          "Package: libcurl4-openssl-dev",
          "Status: install ok installed",
          "",
          "dpkg-query: package 'libgsl-dev' is not installed"
        )
      )
    },
    os_release_path = os_ubuntu
  )
  expect_false(chk_apt_miss$ok)
  expect_identical(chk_apt_miss$lib_probe_method, "dpkg-query")
  expect_true(all(c("g++", "gfortran", "pkg-config") %in% chk_apt_miss$missing_tools))
  expect_true("libgsl-dev" %in% chk_apt_miss$missing_libs)
  expect_false("libcurl4-openssl-dev" %in% chk_apt_miss$missing_libs)
  expect_match(chk_apt_miss$warning, "apt-get", fixed = TRUE)
  expect_match(chk_apt_miss$warning, "README.md", fixed = TRUE)

  chk_apt_ok <- check_linux_toolchain_preflight(
    sysname = "Linux",
    which_fn = function(x) paste0("/usr/bin/", x),
    runner = function(command, args, env) list(status = 0L, output = dpkg_all_ok),
    os_release_path = os_ubuntu
  )
  expect_true(chk_apt_ok$ok)
  expect_length(chk_apt_ok$missing_tools, 0L)
  expect_length(chk_apt_ok$missing_libs, 0L)

  # Non-Debian Linux falls back to ldconfig -p cleanly (and checks /sbin/ldconfig when ldconfig is not on PATH)
  chk_ld_miss <- check_linux_toolchain_preflight(
    sysname = "Linux",
    which_fn = function(x) if (identical(x, "dpkg-query")) "" else paste0("/usr/bin/", x),
    runner = function(command, args, env) {
      expect_identical(command, "ldconfig")
      list(
        status = 0L,
        output = c(
          "\tlibcurl.so.4 (libc6,x86-64) => /lib64/libcurl.so.4",
          "\tlibssl.so.3 (libc6,x86-64) => /lib64/libssl.so.3"
        )
      )
    },
    os_release_path = os_fedora,
    file_exists_fn = function(p) FALSE
  )
  expect_false(chk_ld_miss$ok)
  expect_identical(chk_ld_miss$lib_probe_method, "ldconfig")
  expect_true("libgsl" %in% chk_ld_miss$missing_libs)
  expect_false("libcurl" %in% chk_ld_miss$missing_libs)

  chk_sbin_ld <- check_linux_toolchain_preflight(
    sysname = "Linux",
    which_fn = function(x) if (x %in% c("dpkg-query", "ldconfig")) "" else paste0("/usr/bin/", x),
    runner = function(command, args, env) {
      expect_identical(command, "/sbin/ldconfig")
      list(status = 0L, output = "\tlibcurl.so.4 (libc6,x86-64) => /lib64/libcurl.so.4")
    },
    os_release_path = os_fedora,
    file_exists_fn = function(p) identical(p, "/sbin/ldconfig")
  )
  expect_false(chk_sbin_ld$ok)
  expect_identical(chk_sbin_ld$lib_probe_method, "ldconfig")
  expect_false("libcurl" %in% chk_sbin_ld$missing_libs)
  expect_true("libssl" %in% chk_sbin_ld$missing_libs)

  chk_linux_on_mac <- check_linux_toolchain_preflight(
    sysname = "Darwin",
    which_fn = function(...) stop("Linux toolchain probe must not run on macOS"),
    runner = function(...) stop("Linux toolchain runner must not run on macOS")
  )
  expect_true(chk_linux_on_mac$ok)
  expect_identical(chk_linux_on_mac$status, "skipped")

  # 4. sudo R / root execution (effective_user == "root" and uid == 0)
  chk_root_name <- check_root_user_preflight(
    sysname = "Linux",
    effective_user = "root",
    sudo_user = "student"
  )
  expect_false(chk_root_name$ok)
  expect_true(chk_root_name$is_root)
  expect_match(chk_root_name$warning, "sudo R", fixed = TRUE)
  expect_match(chk_root_name$warning, "SUDO_USER='student'", fixed = TRUE)

  chk_root_uid <- check_root_user_preflight(
    sysname = "Darwin",
    effective_user = "unknown",
    sudo_user = "",
    runner = function(command, args, env) {
      expect_identical(command, "id")
      expect_identical(args, "-u")
      list(status = 0L, output = "0")
    }
  )
  expect_false(chk_root_uid$ok)
  expect_true(chk_root_uid$is_root)

  chk_non_root <- check_root_user_preflight(
    sysname = "Darwin",
    effective_user = "student",
    uid = 501L
  )
  expect_true(chk_non_root$ok)
  expect_false(chk_non_root$is_root)

  # 5. < 3 GB free disk space vs >= 3 GB
  chk_disk_low <- check_disk_space_preflight(
    path = file.path(tmp_dir, "nonexistent-prefix"),
    min_gb = 3.0,
    sysname = "Linux",
    runner = function(command, args, env) {
      expect_identical(command, "df")
      expect_identical(args[1L], "-Pk")
      expect_identical(args[2L], tmp_dir)
      list(
        status = 0L,
        output = c(
          "Filesystem 1024-blocks Used Available Capacity Mounted on",
          "/dev/sda1 10000000 8000000 2097152 80% /"
        )
      )
    }
  )
  expect_false(chk_disk_low$ok)
  expect_equal(chk_disk_low$avail_gb, 2.0, tolerance = 1e-6)
  expect_match(chk_disk_low$warning, "2\\.00 GiB")
  expect_match(chk_disk_low$warning, "3\\.0 GiB")

  chk_disk_ok <- check_disk_space_preflight(
    path = tmp_dir,
    min_gb = 3.0,
    sysname = "Darwin",
    runner = function(command, args, env) {
      list(
        status = 0L,
        output = c(
          "Filesystem 1024-blocks Used Available Capacity Mounted on",
          "/dev/disk3s5 200000000 100000000 52428800 50% /"
        )
      )
    }
  )
  expect_true(chk_disk_ok$ok)
  expect_equal(chk_disk_ok$avail_gb, 50.0, tolerance = 1e-6)

  # Windows skips Unix-only checks without invoking Unix binaries
  win_res <- run_preflight_checks(
    prefix = tmp_dir,
    sysname = "Windows",
    r_version = "4.6.1",
    runner = function(...) stop("Unix tools must not run on Windows")
  )
  expect_true(win_res$ok)
  expect_identical(win_res$checks$r_version$status, "ok")
  expect_identical(win_res$checks$macos_clt$status, "skipped")
  expect_identical(win_res$checks$linux_toolchain$status, "skipped")
  expect_identical(win_res$checks$root_user$status, "skipped")
  expect_identical(win_res$checks$disk_space$status, "skipped")
})

test_that("conda_whats_installed emits all 5 preflight checks as non-blocking Step 1 warnings preserving D5 schema", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "mf")
  fake_env_bin <- file.path(fake_prefix, "envs", "biol4315", "bin")
  fake_renviron <- file.path(tmp_dir, "test.Renviron")
  os_ubuntu <- file.path(tmp_dir, "os-ubuntu")
  writeLines(c("ID=ubuntu", "ID_LIKE=debian", "VERSION_CODENAME=noble"), os_ubuntu)

  mock_downstream <- function(platform_obj) {
    local_mocked_bindings(
      assert_supported_os = function(...) invisible(TRUE),
      resolve_platform = function(...) platform_obj,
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
          renviron_updated = FALSE,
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
          failure_summary_path = NA_character_,
          message = "all installed"
        )
      },
      .env = parent.frame()
    )
  }

  # Scenario A: macOS with R < 4.6, missing Xcode CLT, root user, < 3 GB disk
  real_run_preflight <- run_preflight_checks
  mac_platform <- resolve_platform(sysname = "Darwin", machine = "arm64", env = character(), proc_version_path = "")
  linux_platform <- resolve_platform(sysname = "Linux", machine = "x86_64", env = character(), proc_version_path = "")
  mock_downstream(mac_platform)
  local_mocked_bindings(
    run_preflight_checks = function(prefix = NULL, sysname = "Darwin", ...) {
      real_run_preflight(
        prefix = prefix,
        sysname = sysname,
        r_version = "4.3.3",
        effective_user = "root",
        sudo_user = "student",
        runner = function(command, args, env) {
          if (identical(command, "xcode-select")) {
            list(status = 2L, output = "missing clt")
          } else if (identical(command, "df")) {
            list(status = 0L, output = c("Filesystem 1024-blocks Used Available Capacity Mounted on", "/dev/disk3s5 10000000 9000000 1048576 90% /"))
          } else {
            list(status = 0L, output = "0")
          }
        }
      )
    }
  )

  mac_warnings <- character()
  mac_report <- withCallingHandlers(
    suppressMessages(
      conda_whats_installed(
        prefix = fake_prefix,
        renviron_path = fake_renviron,
        update_shell_rc = FALSE
      )
    ),
    warning = function(w) {
      mac_warnings <<- c(mac_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_true(mac_report$ok)
  expect_identical(
    names(mac_report),
    c("ok", "platform", "conda", "env", "path", "shell_init", "r_packages")
  )
  expect_true(any(grepl("4\\.3\\.3.*4\\.6\\.0", mac_warnings)))
  expect_true(any(grepl("xcode-select --install", mac_warnings, fixed = TRUE)))
  expect_true(any(grepl("sudo R", mac_warnings, fixed = TRUE)))
  expect_true(any(grepl("Low free disk space", mac_warnings, fixed = TRUE)))

  # Scenario B: Ubuntu Linux with missing apt toolchain & libraries
  mock_downstream(linux_platform)
  local_mocked_bindings(
    run_preflight_checks = function(prefix = NULL, sysname = "Linux", ...) {
      real_run_preflight(
        prefix = prefix,
        sysname = sysname,
        r_version = "4.6.1",
        effective_user = "student",
        uid = 1000L,
        which_fn = function(x) if (identical(x, "dpkg-query")) "/usr/bin/dpkg-query" else "",
        os_release_path = os_ubuntu,
        runner = function(command, args, env) {
          if (identical(command, "dpkg-query")) {
            list(status = 1L, output = "dpkg-query: package 'libcurl4-openssl-dev' is not installed")
          } else if (identical(command, "df")) {
            list(status = 0L, output = c("Filesystem 1024-blocks Used Available Capacity Mounted on", "/dev/sda1 50000000 10000000 41943040 20% /"))
          } else {
            list(status = 0L, output = "")
          }
        }
      )
    }
  )

  linux_warnings <- character()
  linux_report <- withCallingHandlers(
    suppressMessages(
      conda_whats_installed(
        prefix = fake_prefix,
        renviron_path = fake_renviron,
        update_shell_rc = FALSE
      )
    ),
    warning = function(w) {
      linux_warnings <<- c(linux_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_true(linux_report$ok)
  expect_identical(
    names(linux_report),
    c("ok", "platform", "conda", "env", "path", "shell_init", "r_packages")
  )
  expect_length(linux_warnings, 1L)
  expect_match(linux_warnings[1L], "apt-get", fixed = TRUE)
  expect_match(linux_warnings[1L], "gcc", fixed = TRUE)
})

test_that("probe_renviron_tools_subprocess uses --no-init-file (never --vanilla) and strips Conda from PATH", {
  # Pure POSIX paths so mocked sysname = "Linux" test never contains Windows drive colons (C:/)
  mock_env_bin <- "/opt/biol4315-mock/mf/envs/biol4315/bin"
  mock_condabin <- "/opt/biol4315-mock/mf/condabin"
  mock_renv_file <- "/opt/biol4315-mock/test.Renviron"

  # Mocked runner works identically across macOS, Linux, and Windows CI
  captured <- NULL
  res_mock <- probe_renviron_tools_subprocess(
    tools = course_conda_tools(),
    renviron_path = mock_renv_file,
    env_bin = mock_env_bin,
    condabin = mock_condabin,
    sysname = "Linux",
    base_path = paste(mock_env_bin, "/usr/local/bin", mock_condabin, "/usr/bin:/bin", sep = ":"),
    runner = function(command, args, env) {
      captured <<- list(command = command, args = args, env = env)
      list(
        status = 0L,
        output = c(
          "some harmless stderr noise",
          paste("BIOL4315_WHICH", "hisat2", paste0(mock_env_bin, "/hisat2"), sep = "\t"),
          paste("BIOL4315_WHICH", "samtools", paste0(mock_env_bin, "/samtools"), sep = "\t"),
          paste("BIOL4315_WHICH", "bowtie2", "", sep = "\t"),
          paste("BIOL4315_WHICH", "bwa", paste0(mock_env_bin, "/bwa"), sep = "\t"),
          paste("BIOL4315_WHICH", "wget", "/usr/bin/wget", sep = "\t")
        )
      )
    }
  )

  expect_true(res_mock$ok)
  expect_true("--no-init-file" %in% captured$args)
  expect_true("--no-restore" %in% captured$args)
  expect_true("--no-save" %in% captured$args)
  expect_false("--vanilla" %in% captured$args)
  expect_true(paste0("R_ENVIRON_USER=", mock_renv_file) %in% captured$env)
  path_entry <- grep("^PATH=", captured$env, value = TRUE)
  expect_length(path_entry, 1L)
  expect_false(grepl(mock_env_bin, path_entry, fixed = TRUE))
  expect_false(grepl(mock_condabin, path_entry, fixed = TRUE))
  expect_match(path_entry, "/usr/bin", fixed = TRUE)

  expect_identical(unname(res_mock$resolved[["hisat2"]]), paste0(mock_env_bin, "/hisat2"))
  expect_identical(unname(res_mock$resolved[["bowtie2"]]), "")
  expect_identical(unname(res_mock$resolved[["wget"]]), "/usr/bin/wget")

  # Real isolated Unix Rscript subprocess check (gated without skip() so 0 skips on Windows)
  if (.Platform$OS.type == "unix") {
    tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
    env_bin <- file.path(tmp_dir, "mf", "envs", "biol4315", "bin")
    condabin <- file.path(tmp_dir, "mf", "condabin")
    renv_file <- file.path(tmp_dir, "test.Renviron")

    dir.create(env_bin, recursive = TRUE, showWarnings = FALSE)
    tools <- course_conda_tools()
    for (t in tools) {
      shim <- file.path(env_bin, t)
      writeLines(c("#!/bin/sh", "exit 0"), shim)
      Sys.chmod(shim, mode = "0755")
    }

    update_renviron_path(
      env_bin = env_bin,
      condabin = condabin,
      renviron_path = renv_file,
      sysname = Sys.info()[["sysname"]]
    )

    real_ok <- probe_renviron_tools_subprocess(
      tools = tools,
      renviron_path = renv_file,
      env_bin = env_bin,
      condabin = condabin,
      sysname = Sys.info()[["sysname"]],
      base_path = paste(env_bin, "/usr/bin:/bin", sep = ":")
    )
    expect_true(real_ok$ok)
    for (t in c("hisat2", "samtools", "bowtie2", "bwa")) {
      expect_true(nzchar(real_ok$resolved[[t]]), info = t)
      expect_identical(basename(real_ok$resolved[[t]]), t)
    }

    # Conflicting trailing PATH= override in .Renviron hides the tools in fresh subprocess
    renv_override <- file.path(tmp_dir, "override.Renviron")
    writeLines(
      c(
        readLines(renv_file, warn = FALSE),
        'PATH="/usr/bin:/bin"'
      ),
      renv_override
    )
    real_broken <- probe_renviron_tools_subprocess(
      tools = c("hisat2", "bowtie2"),
      renviron_path = renv_override,
      env_bin = env_bin,
      condabin = condabin,
      sysname = Sys.info()[["sysname"]],
      base_path = paste(env_bin, "/usr/bin:/bin", sep = ":")
    )
    expect_true(real_broken$ok)
    expect_identical(unname(real_broken$resolved[["hisat2"]]), "")
    expect_identical(unname(real_broken$resolved[["bowtie2"]]), "")
  }
})

test_that("doctor_cli_tools_status distinguishes ok, restart_needed, renviron override, and missing_on_disk", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  env_bin <- file.path(tmp_dir, "mf", "envs", "biol4315", "bin")
  condabin <- file.path(tmp_dir, "mf", "condabin")
  tools <- course_conda_tools()
  resolved_all <- stats::setNames(file.path(env_bin, tools), tools)

  renv_good <- file.path(tmp_dir, "good.Renviron")
  writeLines(
    c(
      "# >>> Biol4315setup initialize >>>",
      paste0('PATH="', env_bin, ":", condabin, ':${PATH:-/usr/bin:/bin}"'),
      "# <<< Biol4315setup initialize <<<"
    ),
    renv_good
  )

  # 1. All healthy
  res_ok <- doctor_cli_tools_status(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renv_good,
    sysname = "Darwin",
    is_executable_fn = function(p) TRUE,
    which_fn = function(t) resolved_all[[t]],
    subprocess_probe_fn = function(...) list(ok = TRUE, status = "ok", resolved = resolved_all, message = "ok")
  )
  expect_true(res_ok$ok)
  expect_identical(res_ok$diagnosis, "ok")

  # 2. On disk + visible in fresh .Renviron + missing in current session -> restart R / RStudio
  res_restart <- doctor_cli_tools_status(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renv_good,
    sysname = "Darwin",
    is_executable_fn = function(p) TRUE,
    which_fn = function(t) if (identical(t, "wget")) "/usr/bin/wget" else "",
    subprocess_probe_fn = function(...) list(ok = TRUE, status = "ok", resolved = resolved_all, message = "ok")
  )
  expect_false(res_restart$ok)
  expect_identical(res_restart$diagnosis, "restart_needed")
  expect_identical(res_restart$restart_needed, c("hisat2", "samtools", "bowtie2", "bwa"))
  expect_match(res_restart$diagnosis_message, "restart R / RStudio", ignore.case = TRUE)

  # 3. On disk + NOT visible in fresh .Renviron (missing .Renviron block)
  renv_missing <- file.path(tmp_dir, "does-not-exist.Renviron")
  res_no_renv <- doctor_cli_tools_status(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renv_missing,
    sysname = "Linux",
    is_executable_fn = function(p) TRUE,
    which_fn = function(t) "",
    subprocess_probe_fn = function(...) {
      list(
        ok = TRUE,
        status = "ok",
        resolved = stats::setNames(rep("", length(tools)), tools),
        message = "ok"
      )
    }
  )
  expect_false(res_no_renv$ok)
  expect_identical(res_no_renv$diagnosis, "renviron_missing_or_override")
  expect_match(res_no_renv$diagnosis_message, "NOT visible in fresh \\.Renviron session")
  expect_match(res_no_renv$diagnosis_message, "missing from \\.Renviron")

  # 4. On disk + NOT visible in fresh .Renviron (conflicting trailing PATH= override)
  renv_conflict <- file.path(tmp_dir, "conflict.Renviron")
  writeLines(
    c(
      "# >>> Biol4315setup initialize >>>",
      paste0('PATH="', env_bin, ":", condabin, ':${PATH:-/usr/bin:/bin}"'),
      "# <<< Biol4315setup initialize <<<",
      'PATH="/usr/bin:/bin"'
    ),
    renv_conflict
  )
  res_conflict <- doctor_cli_tools_status(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renv_conflict,
    sysname = "Linux",
    is_executable_fn = function(p) TRUE,
    which_fn = function(t) "",
    subprocess_probe_fn = function(...) {
      list(
        ok = TRUE,
        status = "ok",
        resolved = stats::setNames(rep("", length(tools)), tools),
        message = "ok"
      )
    }
  )
  expect_false(res_conflict$ok)
  expect_identical(res_conflict$diagnosis, "renviron_missing_or_override")
  expect_true(res_conflict$renviron$has_trailing_path_override)
  expect_match(res_conflict$diagnosis_message, "later PATH= line", fixed = TRUE)

  # 5. Missing on disk
  res_disk_miss <- doctor_cli_tools_status(
    env_bin = env_bin,
    condabin = condabin,
    renviron_path = renv_good,
    sysname = "Darwin",
    is_executable_fn = function(p) !grepl("bwa$", p),
    which_fn = function(t) resolved_all[[t]],
    subprocess_probe_fn = function(...) list(ok = TRUE, status = "ok", resolved = resolved_all, message = "ok")
  )
  expect_false(res_disk_miss$ok)
  expect_identical(res_disk_miss$diagnosis, "missing_on_disk")
  expect_identical(res_disk_miss$missing_on_disk, "bwa")
})

test_that("doctor_r_packages_status distinguishes ok, missing, and installed-but-load_failed (.so) packages", {
  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)
  expect_length(all_pkgs, 28L)

  # 1. All 28 installed and loadable
  res_all_ok <- doctor_r_packages_status(
    installed_fn = function() all_pkgs,
    require_ns_fn = function(pkg) TRUE
  )
  expect_true(res_all_ok$ok)
  expect_identical(res_all_ok$total, 28L)
  expect_length(res_all_ok$ok_pkgs, 28L)
  expect_length(res_all_ok$missing, 0L)
  expect_length(res_all_ok$load_failed, 0L)

  # 2. Mix of ok, missing ('phyloseq'), and load_failed ('vegan' returns FALSE, 'DESeq2' throws .so error)
  installed_subset <- setdiff(all_pkgs, "phyloseq")
  res_mixed <- doctor_r_packages_status(
    installed_fn = function() installed_subset,
    require_ns_fn = function(pkg) {
      if (identical(pkg, "vegan")) return(FALSE)
      if (identical(pkg, "DESeq2")) stop("unable to load shared object: libgsl.so.27: cannot open shared object file")
      TRUE
    }
  )
  expect_false(res_mixed$ok)
  expect_identical(res_mixed$missing, "phyloseq")
  expect_identical(res_mixed$load_failed, c("vegan", "DESeq2"))
  expect_length(res_mixed$ok_pkgs, 25L)
  expect_identical(unname(res_mixed$status[["phyloseq"]]), "missing")
  expect_identical(unname(res_mixed$status[["vegan"]]), "load_failed")
  expect_identical(unname(res_mixed$status[["DESeq2"]]), "load_failed")
  expect_identical(unname(res_mixed$status[["knitr"]]), "ok")
})

test_that("biol4315_doctor prints plain-text secret-free card, returns invisibly, and is strictly read-only", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "mf")
  fake_env_bin <- file.path(fake_prefix, "envs", "biol4315", "bin")
  fake_renv <- file.path(tmp_dir, "secret.Renviron")
  secret_pat <- "ghp_SUPER_SECRET_TOKEN_DO_NOT_PRINT_12345"
  secret_api <- "sk-secret-api-value-98765"

  renv_content <- c(
    paste0("GITHUB_PAT=", secret_pat),
    paste0("MY_API_KEY=", secret_api),
    "# >>> Biol4315setup initialize >>>",
    paste0('PATH="', fake_env_bin, ":", file.path(fake_prefix, "condabin"), ':${PATH:-/usr/bin:/bin}"'),
    "# <<< Biol4315setup initialize <<<"
  )
  writeLines(renv_content, fake_renv)
  before_raw <- readBin(fake_renv, what = "raw", n = file.info(fake_renv)$size)

  withr::local_envvar(GITHUB_PAT = secret_pat, MY_API_KEY = secret_api)

  pkgs <- course_r_packages()
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)
  tools <- course_conda_tools()
  resolved_all <- stats::setNames(file.path(fake_env_bin, tools), tools)

  real_cli_status <- doctor_cli_tools_status
  real_r_pkg_status <- doctor_r_packages_status

  local_mocked_bindings(
    doctor_package_info = function(...) {
      list(
        name = "Biol4315setup",
        version = "0.3.0",
        remote_ref = "v0.3.0",
        remote_sha = "9280532abcdef1234567890",
        remote_sha_short = "9280532",
        display = "Biol4315setup 0.3.0 (ref: v0.3.0, sha: 9280532)"
      )
    },
    doctor_platform_info = function(...) {
      list(
        supported = TRUE,
        sysname = "Darwin",
        machine = "arm64",
        os = "macos",
        subdir = "osx-arm64",
        path_order = "prepend",
        wsl = list(is_wsl = FALSE, wsl_version = NA_character_, distro = NA_character_),
        ubuntu_codename = NA_character_,
        display = "Darwin arm64 (osx-arm64)"
      )
    },
    doctor_bioc_version = function() "3.22",
    doctor_lib_paths = function(...) {
      paths <- c(file.path(tmp_dir, "user-lib"), file.path(tmp_dir, "sys-lib"))
      list(
        paths = paths,
        writable = stats::setNames(c(TRUE, FALSE), paths),
        any_writable = TRUE
      )
    },
    doctor_conda_status = function(prefix = NULL, env_name = "biol4315", ...) {
      list(
        found = TRUE,
        prefix = fake_prefix,
        source = "explicit_prefix",
        conda_bin = file.path(fake_prefix, "bin", "conda"),
        mamba_bin = file.path(fake_prefix, "bin", "mamba"),
        solver = "mamba",
        solver_bin = file.path(fake_prefix, "bin", "mamba"),
        env_name = env_name,
        env_path = file.path(fake_prefix, "envs", env_name),
        env_bin = fake_env_bin,
        condabin = file.path(fake_prefix, "condabin"),
        env_exists = TRUE
      )
    },
    run_preflight_checks = function(...) {
      list(
        ok = TRUE,
        checks = list(
          r_version = list(id = "r_version", label = "R version", ok = TRUE, status = "ok", detail = "R 4.6.1 (>= 4.6.0)", warning = NA_character_),
          macos_clt = list(id = "macos_clt", label = "macOS Xcode CLT", ok = TRUE, status = "ok", detail = "Installed (/Library/Developer/CommandLineTools)", warning = NA_character_),
          linux_toolchain = list(id = "linux_toolchain", label = "Linux toolchain/libs", ok = TRUE, status = "skipped", detail = "Not applicable (non-macOS)", warning = NA_character_),
          root_user = list(id = "root_user", label = "User privileges", ok = TRUE, status = "ok", detail = "Non-root user (student)", warning = NA_character_),
          disk_space = list(id = "disk_space", label = "Free disk space", ok = TRUE, status = "ok", detail = "40.00 GiB free (>= 3.0 GiB)", warning = NA_character_)
        ),
        warnings = character()
      )
    },
    doctor_cli_tools_status = function(env_bin, condabin, renviron_path, sysname, ...) {
      real_cli_status(
        env_bin = env_bin,
        condabin = condabin,
        renviron_path = renviron_path,
        sysname = sysname,
        is_executable_fn = function(p) TRUE,
        which_fn = function(t) resolved_all[[t]],
        subprocess_probe_fn = function(...) list(ok = TRUE, status = "ok", resolved = resolved_all, message = "ok")
      )
    },
    doctor_r_packages_status = function(...) {
      real_r_pkg_status(
        installed_fn = function() all_pkgs,
        require_ns_fn = function(pkg) TRUE
      )
    }
  )

  vis <- NULL
  printed <- utils::capture.output(
    vis <- withVisible(
      biol4315_doctor(prefix = fake_prefix, renviron_path = fake_renv)
    )
  )

  expect_false(vis$visible)
  res <- vis$value
  expect_true(res$ok)
  expect_identical(
    names(res),
    c("ok", "package", "platform", "r_version", "bioc_version", "lib_paths", "preflight", "conda", "cli_tools", "r_packages", "card_lines")
  )
  expect_identical(printed, res$card_lines)

  # Plain text: zero CR, zero ANSI escape codes
  expect_false(any(grepl("\r", printed, fixed = TRUE)))
  expect_false(any(grepl("\033\\[", printed)))
  expect_false(any(grepl("\x1b\\[", printed)))

  # Secret-free: neither card nor returned list leaks GITHUB_PAT or API keys
  all_printed <- paste(printed, collapse = "\n")
  expect_false(grepl(secret_pat, all_printed, fixed = TRUE))
  expect_false(grepl(secret_api, all_printed, fixed = TRUE))
  expect_false(grepl("GITHUB_PAT", all_printed, fixed = TRUE))
  serialized <- paste(capture.output(str(res)), collapse = "\n")
  expect_false(grepl(secret_pat, serialized, fixed = TRUE))
  expect_false(grepl(secret_api, serialized, fixed = TRUE))

  # Card contains expected diagnostic sections
  expect_match(all_printed, "Biol4315setup 0\\.3\\.0 \\(ref: v0\\.3\\.0, sha: 9280532\\)")
  expect_match(all_printed, "Darwin arm64 \\(osx-arm64\\)")
  expect_match(all_printed, "Bioconductor 3\\.22")
  expect_match(all_printed, "writable")
  expect_match(all_printed, "read-only")
  expect_match(all_printed, "5/5 on disk, 5/5 in session, 5/5 in fresh \\.Renviron")
  expect_match(all_printed, "28/28 loadable, 0 missing, 0 load_failed")
  expect_match(all_printed, "=== Overall: OK ===")

  # Strictly read-only: .Renviron untouched and non-existent prefix not created
  after_raw <- readBin(fake_renv, what = "raw", n = file.info(fake_renv)$size)
  expect_identical(after_raw, before_raw)
  expect_false(dir.exists(fake_prefix))

  # Non-existent .Renviron is never created either
  nonexistent_renv <- file.path(tmp_dir, "never-created.Renviron")
  utils::capture.output(
    res_no_file <- biol4315_doctor(prefix = fake_prefix, renviron_path = nonexistent_renv)
  )
  expect_false(file.exists(nonexistent_renv))
})

test_that("biol4315_doctor handles native Windows and load_failed/restart issues cleanly without erroring", {
  tmp_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = FALSE)
  fake_prefix <- file.path(tmp_dir, "mf")
  fake_renv <- file.path(tmp_dir, "missing.Renviron")

  # Native Windows graceful diagnostic card (zero stop(), zero Unix commands)
  real_platform_info <- doctor_platform_info
  real_r_pkg_status <- doctor_r_packages_status
  local_mocked_bindings(
    doctor_platform_info = function(...) real_platform_info(sysname = "Windows", machine = "x86-64"),
    doctor_bioc_version = function() NA_character_,
    doctor_lib_paths = function(...) list(paths = tmp_dir, writable = stats::setNames(TRUE, tmp_dir), any_writable = TRUE),
    doctor_conda_status = function(prefix = NULL, env_name = "biol4315", ...) {
      list(
        found = FALSE,
        prefix = fake_prefix,
        source = "explicit_prefix",
        conda_bin = NA_character_,
        mamba_bin = NA_character_,
        solver = "none",
        solver_bin = NA_character_,
        env_name = env_name,
        env_path = file.path(fake_prefix, "envs", env_name),
        env_bin = file.path(fake_prefix, "envs", env_name, "bin"),
        condabin = file.path(fake_prefix, "condabin"),
        env_exists = FALSE
      )
    },
    doctor_r_packages_status = function(...) {
      pkgs <- course_r_packages()
      all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)
      real_r_pkg_status(
        installed_fn = function() setdiff(all_pkgs, "phyloseq"),
        require_ns_fn = function(pkg) !identical(pkg, "DESeq2")
      )
    }
  )

  win_card <- utils::capture.output(
    win_diag <- biol4315_doctor(prefix = fake_prefix, renviron_path = fake_renv)
  )
  win_text <- paste(win_card, collapse = "\n")
  expect_false(win_diag$ok)
  expect_false(win_diag$platform$supported)
  expect_match(win_text, "WSL2 Ubuntu")
  expect_match(win_text, "\\[MISS\\] Missing \\(1\\): phyloseq")
  expect_match(win_text, "\\[FAIL\\] Installed but failed to load \\(1\\): DESeq2")
  expect_match(win_text, "=== Overall: ISSUES FOUND ===")
  expect_false(file.exists(fake_renv))

  # Invalid env_name fails fast
  expect_error(
    biol4315_doctor(env_name = "bad name"),
    "'env_name' must be a single non-empty name",
    fixed = TRUE
  )
})

test_that("doctor_bioc_version is strictly offline and handles BiocVersion, absent pkg, and R_BIOC_VERSION", {
  # Guard: BiocManager::version() must never be invoked (would hit bioconductor.org over network)
  local_mocked_bindings(
    version = function(...) stop("BiocManager::version() must never be called by doctor_bioc_version()"),
    .package = "BiocManager"
  )

  # (a) Installed BiocVersion metadata parsed to major.minor
  expect_identical(
    doctor_bioc_version(
      bioc_env = "",
      pkg_desc_fn = function(pkg, fields = NULL) {
        expect_identical(pkg, "BiocVersion")
        expect_identical(fields, "Version")
        "3.24.0"
      }
    ),
    "3.24"
  )
  expect_identical(
    doctor_bioc_version(
      bioc_env = "",
      pkg_desc_fn = function(pkg, fields = NULL) "3.22"
    ),
    "3.22"
  )

  # (b) Absent BiocVersion returns NA_character_ silently with zero warnings and zero network calls
  expect_no_warning(
    res_missing <- doctor_bioc_version(
      bioc_env = "",
      pkg_desc_fn = function(pkg, fields = NULL) {
        warning("no package 'BiocVersion' was found")
        NA
      }
    )
  )
  expect_identical(res_missing, NA_character_)

  expect_no_warning(
    res_err <- doctor_bioc_version(
      bioc_env = "",
      pkg_desc_fn = function(pkg, fields = NULL) stop("simulated read error")
    )
  )
  expect_identical(res_err, NA_character_)

  # (c) R_BIOC_VERSION env var override takes precedence (trimmed)
  withr::with_envvar(c(R_BIOC_VERSION = "  3.23  "), {
    expect_identical(
      doctor_bioc_version(
        pkg_desc_fn = function(...) stop("packageDescription must not run when R_BIOC_VERSION is set")
      ),
      "3.23"
    )
  })
})

test_that("doctor_package_info and doctor_lib_paths handle remote metadata, local fallback, and writability", {
  info_remote <- doctor_package_info(
    pkg = "Biol4315setup",
    pkg_desc_fn = function(p) {
      list(Version = "0.3.0", RemoteRef = "v0.3.0", RemoteSha = "9280532abcdef9876543210")
    }
  )
  expect_identical(info_remote$version, "0.3.0")
  expect_identical(info_remote$remote_ref, "v0.3.0")
  expect_identical(info_remote$remote_sha_short, "9280532")
  expect_identical(info_remote$display, "Biol4315setup 0.3.0 (ref: v0.3.0, sha: 9280532)")

  info_local <- doctor_package_info(
    pkg = "Biol4315setup",
    pkg_desc_fn = function(p) list(Version = "0.3.0")
  )
  expect_identical(info_local$version, "0.3.0")
  expect_true(is.na(info_local$remote_ref))
  expect_true(is.na(info_local$remote_sha))
  expect_identical(info_local$display, "Biol4315setup 0.3.0 (local/dev install)")

  info_missing <- doctor_package_info(
    pkg = "Biol4315setup",
    pkg_desc_fn = function(p) stop("not installed")
  )
  expect_identical(info_missing$version, "unknown")

  libs_mixed <- doctor_lib_paths(
    paths = c("/user/lib", "/sys/lib"),
    access_fn = function(p, mode) if (identical(p, "/user/lib")) 0L else -1L
  )
  expect_true(libs_mixed$any_writable)
  expect_identical(unname(libs_mixed$writable), c(TRUE, FALSE))

  libs_ro <- doctor_lib_paths(
    paths = c("/sys/lib"),
    access_fn = function(p, mode) -1L
  )
  expect_false(libs_ro$any_writable)
})

test_that("package_setup captures warnings via withCallingHandlers into tempdir summary without swallowing warnings", {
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
  all_pkgs <- c(pkgs$cran, pkgs$bioconductor, pkgs$github_pkg)

  # 1. Partial failure with CRAN warning + Bioconductor warning + GitHub error:
  #    - Warnings MUST still propagate (never swallowed)
  #    - tempdir() failure summary file written with captured warnings & errors
  #    - Summary file path & root cause excerpt reported in message and return value
  installed_state <- setdiff(all_pkgs, c("vegan", "DESeq2", "compGenomRData"))
  observed_warnings <- character()
  observed_messages <- character()

  res_fail <- withCallingHandlers(
    package_setup(
      installed_fn = function() installed_state,
      cran_install_fn = function(p) {
        warning("configure: error: libcurl4-openssl-dev not found", call. = FALSE)
        warning("installation of package 'vegan' had non-zero exit status", call. = FALSE)
      },
      bioc_install_fn = function(p) {
        warning("installation of package 'DESeq2' had non-zero exit status", call. = FALSE)
      },
      github_install_fn = function(url) {
        stop("HTTP 503 Service Unavailable")
      },
      sysname = "Darwin",
      machine = "arm64",
      probe_url_fn = function(url, user_agent) FALSE,
      show_progress = TRUE
    ),
    warning = function(w) {
      observed_warnings <<- c(observed_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      observed_messages <<- c(observed_messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  withr::defer(if (!is.na(res_fail$failure_summary_path)) unlink(res_fail$failure_summary_path))

  expect_false(res_fail$ok)
  expect_identical(res_fail$status, "partial_failure")
  expect_identical(res_fail$all_failed, c("vegan", "DESeq2", "compGenomRData"))

  # Warnings were NOT swallowed
  expect_true(any(grepl("libcurl4-openssl-dev not found", observed_warnings, fixed = TRUE)))
  expect_true(any(grepl("installation of package 'vegan' had non-zero exit status", observed_warnings, fixed = TRUE)))
  expect_true(any(grepl("installation of package 'DESeq2' had non-zero exit status", observed_warnings, fixed = TRUE)))
  expect_true(any(grepl("HTTP 503 Service Unavailable", observed_warnings, fixed = TRUE)))

  # Failure summary file exists in tempdir() and contains all captured root causes
  expect_true(is.character(res_fail$failure_summary_path) && !is.na(res_fail$failure_summary_path))
  expect_true(file.exists(res_fail$failure_summary_path))
  expect_identical(
    normalizePath(dirname(res_fail$failure_summary_path), winslash = "/", mustWork = FALSE),
    normalizePath(tempdir(), winslash = "/", mustWork = FALSE)
  )

  summary_lines <- readLines(res_fail$failure_summary_path, warn = FALSE)
  summary_text <- paste(summary_lines, collapse = "\n")
  expect_false(any(grepl("\r", summary_lines, fixed = TRUE)))
  expect_false(any(grepl("\033\\[", summary_lines)))
  expect_match(summary_text, "Failed packages \\(3\\): vegan, DESeq2, compGenomRData")
  expect_match(summary_text, "libcurl4-openssl-dev not found", fixed = TRUE)
  expect_match(summary_text, "installation of package 'vegan' had non-zero exit status", fixed = TRUE)
  expect_match(summary_text, "installation of package 'DESeq2' had non-zero exit status", fixed = TRUE)
  expect_match(summary_text, "HTTP 503 Service Unavailable", fixed = TRUE)

  # Summary file path and root-cause excerpt surfaced in both progress messages and return message
  expect_match(res_fail$message, res_fail$failure_summary_path, fixed = TRUE)
  expect_match(res_fail$message, "libcurl4-openssl-dev not found", fixed = TRUE)
  expect_true(any(grepl(res_fail$failure_summary_path, observed_messages, fixed = TRUE)))

  # 2. All installs succeed (even with a benign warning) -> NO failure summary file written
  installed_ok <- setdiff(all_pkgs, "vegan")
  ok_warnings <- character()
  res_ok <- withCallingHandlers(
    suppressMessages(
      package_setup(
        installed_fn = function() installed_ok,
        cran_install_fn = function(p) {
          warning("harmless compiler note", call. = FALSE)
          installed_ok <<- union(installed_ok, p)
        },
        sysname = "Darwin",
        machine = "arm64",
        probe_url_fn = function(url, user_agent) FALSE,
        show_progress = TRUE
      )
    ),
    warning = function(w) {
      ok_warnings <<- c(ok_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(res_ok$ok)
  expect_true(is.na(res_ok$failure_summary_path))
  expect_true(any(grepl("harmless compiler note", ok_warnings, fixed = TRUE)))
})
