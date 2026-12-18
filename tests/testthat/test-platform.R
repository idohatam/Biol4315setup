test_that("resolve_platform maps all supported macOS and Linux targets accurately", {
  mac_arm <- resolve_platform(
    sysname = "Darwin",
    machine = "arm64",
    env = character(),
    proc_version_path = ""
  )
  expect_identical(mac_arm$sysname, "Darwin")
  expect_identical(mac_arm$machine, "arm64")
  expect_identical(mac_arm$os, "macos")
  expect_identical(mac_arm$subdir, "osx-arm64")
  expect_identical(
    mac_arm$installer_url,
    "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-MacOSX-arm64.sh"
  )
  expect_identical(mac_arm$path_order, "prepend")
  expect_identical(mac_arm$default_shell, "zsh")
  expect_false(mac_arm$wsl$is_wsl)

  mac_x64 <- resolve_platform(
    sysname = "Darwin",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )
  expect_identical(mac_x64$subdir, "osx-x86_64")
  expect_identical(
    mac_x64$installer_url,
    "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-MacOSX-x86_64.sh"
  )
  expect_identical(mac_x64$path_order, "prepend")
  expect_identical(mac_x64$default_shell, "zsh")

  linux_x64 <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )
  expect_identical(linux_x64$os, "linux")
  expect_identical(linux_x64$subdir, "linux-64")
  expect_identical(
    linux_x64$installer_url,
    "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-x86_64.sh"
  )
  expect_identical(linux_x64$path_order, "append")
  expect_identical(linux_x64$default_shell, "bash")
  expect_false(linux_x64$wsl$is_wsl)

  linux_aarch64 <- resolve_platform(
    sysname = "Linux",
    machine = "aarch64",
    env = character(),
    proc_version_path = ""
  )
  expect_identical(linux_aarch64$subdir, "linux-aarch64")
  expect_identical(
    linux_aarch64$installer_url,
    "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-aarch64.sh"
  )
  expect_identical(linux_aarch64$path_order, "append")
  expect_identical(linux_aarch64$default_shell, "bash")

  linux_arm64 <- resolve_platform(
    sysname = "Linux",
    machine = "arm64",
    env = character(),
    proc_version_path = ""
  )
  expect_identical(linux_arm64$subdir, "linux-aarch64")
  expect_identical(
    linux_arm64$installer_url,
    "https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-aarch64.sh"
  )
  expect_identical(linux_arm64$path_order, "append")
  expect_identical(linux_arm64$default_shell, "bash")
})

test_that("resolve_platform errors informatively on unsupported OS or architecture", {
  expect_error(
    resolve_platform(sysname = "FreeBSD", machine = "x86_64"),
    "Unsupported platform: sysname = 'FreeBSD', machine = 'x86_64'",
    fixed = TRUE
  )
  expect_error(
    resolve_platform(sysname = "Linux", machine = "riscv64"),
    "Unsupported architecture for 'Linux': machine = 'riscv64'",
    fixed = TRUE
  )
  expect_error(
    resolve_platform(sysname = "", machine = "x86_64"),
    "Could not determine operating system",
    fixed = TRUE
  )
  expect_error(
    resolve_platform(sysname = "Linux", machine = NA_character_),
    "Could not determine CPU architecture",
    fixed = TRUE
  )
})

test_that("detect_wsl returns typed metadata for Darwin, native Linux, WSL2, and WSL1", {
  # macOS Darwin always reports non-WSL even if WSL env vars are present
  mac_wsl <- detect_wsl(
    sysname = "Darwin",
    env = c(WSL_DISTRO_NAME = "Ubuntu-24.04", WSL_INTEROP = "/run/WSL/1_interop"),
    proc_version_path = ""
  )
  expect_identical(mac_wsl$is_wsl, FALSE)
  expect_identical(mac_wsl$wsl_version, NA_character_)
  expect_identical(mac_wsl$distro, NA_character_)

  # Native Linux (no WSL env vars, non-Microsoft /proc/version)
  proc_linux <- withr::local_tempfile()
  writeLines("Linux version 6.8.0-45-generic (buildd@lcy02)", proc_linux)
  native_linux <- detect_wsl(
    sysname = "Linux",
    env = c(PATH = "/usr/bin"),
    proc_version_path = proc_linux
  )
  expect_identical(native_linux$is_wsl, FALSE)
  expect_identical(native_linux$wsl_version, NA_character_)
  expect_identical(native_linux$distro, NA_character_)

  # WSL2 via WSL_INTEROP + WSL_DISTRO_NAME
  wsl2_env <- detect_wsl(
    sysname = "Linux",
    env = c(WSL_DISTRO_NAME = "Ubuntu-24.04", WSL_INTEROP = "/run/WSL/42_interop"),
    proc_version_path = proc_linux
  )
  expect_identical(wsl2_env$is_wsl, TRUE)
  expect_identical(wsl2_env$wsl_version, "2")
  expect_identical(wsl2_env$distro, "Ubuntu-24.04")

  # WSL2 via /proc/version microsoft-standard-WSL2 (no env vars)
  proc_wsl2 <- withr::local_tempfile()
  writeLines("Linux version 5.15.167.4-microsoft-standard-WSL2 (root@build)", proc_wsl2)
  wsl2_proc <- detect_wsl(
    sysname = "Linux",
    env = list(),
    proc_version_path = proc_wsl2
  )
  expect_identical(wsl2_proc$is_wsl, TRUE)
  expect_identical(wsl2_proc$wsl_version, "2")
  expect_identical(wsl2_proc$distro, NA_character_)

  # WSL1 via /proc/version Microsoft without WSL2/interop
  proc_wsl1 <- withr::local_tempfile()
  writeLines("Linux version 4.4.0-19041-Microsoft (Microsoft@Microsoft.com)", proc_wsl1)
  wsl1 <- detect_wsl(
    sysname = "Linux",
    env = list(WSL_DISTRO_NAME = "Ubuntu-22.04"),
    proc_version_path = proc_wsl1
  )
  expect_identical(wsl1$is_wsl, TRUE)
  expect_identical(wsl1$wsl_version, "1")
  expect_identical(wsl1$distro, "Ubuntu-22.04")
})

test_that("warn_if_wsl_mnt_prefix warns on /mnt/<drive> under WSL and is silent otherwise", {
  wsl2 <- list(is_wsl = TRUE, wsl_version = "2", distro = "Ubuntu-24.04")
  non_wsl <- list(is_wsl = FALSE, wsl_version = NA_character_, distro = NA_character_)

  expect_warning(
    res_c <- warn_if_wsl_mnt_prefix("/mnt/c/Users/student/miniforge3", wsl2),
    "Windows NTFS mount"
  )
  expect_true(res_c)

  expect_warning(
    res_d <- warn_if_wsl_mnt_prefix("/mnt/D/biol4315/miniforge3", wsl2),
    "Windows NTFS mount"
  )
  expect_true(res_d)

  expect_no_warning(
    res_ext4 <- warn_if_wsl_mnt_prefix("/home/student/miniforge3", wsl2)
  )
  expect_false(res_ext4)

  expect_no_warning(
    res_non_wsl <- warn_if_wsl_mnt_prefix("/mnt/c/Users/student/miniforge3", non_wsl)
  )
  expect_false(res_non_wsl)
})

test_that("warn_if_wsl_mnt_prefix detects symlinks targeting /mnt/<drive> under WSL", {
  skip_on_os("windows")

  wsl2 <- list(is_wsl = TRUE, wsl_version = "2", distro = "Ubuntu-24.04")
  tmp_dir <- withr::local_tempdir()
  link_path <- file.path(tmp_dir, "ntfs-link")
  expect_true(file.symlink("/mnt/c/Users/student", link_path))

  expect_warning(
    res <- warn_if_wsl_mnt_prefix(file.path(link_path, "miniforge3"), wsl2),
    "Windows NTFS mount"
  )
  expect_true(res)
})

test_that("log_platform_info emits banner, Rosetta note, and WSL1 upgrade warning", {
  mac_x64 <- resolve_platform(
    sysname = "Darwin",
    machine = "x86_64",
    env = character(),
    proc_version_path = ""
  )
  msgs_mac <- character()
  withCallingHandlers(
    ret <- log_platform_info(mac_x64),
    message = function(m) {
      msgs_mac <<- c(msgs_mac, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(ret, mac_x64)
  expect_true(any(grepl("Detected platform: sysname = Darwin, machine = x86_64 \\(Conda subdir: osx-x86_64\\)", msgs_mac)))
  expect_true(any(grepl("Rosetta", msgs_mac)))

  proc_wsl1 <- withr::local_tempfile()
  writeLines("Linux version 4.4.0-19041-Microsoft", proc_wsl1)
  linux_wsl1 <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = c(WSL_DISTRO_NAME = "Ubuntu-22.04"),
    proc_version_path = proc_wsl1
  )
  msgs_wsl1 <- character()
  expect_warning(
    withCallingHandlers(
      log_platform_info(linux_wsl1),
      message = function(m) {
        msgs_wsl1 <<- c(msgs_wsl1, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    "wsl --set-version Ubuntu-22.04 2",
    fixed = TRUE
  )
  expect_true(any(grepl("Detected WSL1 \\(Ubuntu-22\\.04\\)", msgs_wsl1)))

  # WSL2 emits message without warning
  linux_wsl2 <- resolve_platform(
    sysname = "Linux",
    machine = "x86_64",
    env = c(WSL_DISTRO_NAME = "Ubuntu-24.04", WSL_INTEROP = "/run/WSL/1_interop"),
    proc_version_path = ""
  )
  expect_no_warning(
    suppressMessages(log_platform_info(linux_wsl2))
  )
})
