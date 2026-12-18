# Biol4315setup 0.2.0

- Added full cross-platform support for macOS (`osx-arm64`, `osx-x86_64`), Linux (`linux-64`, `linux-aarch64`), and Windows via WSL2 Ubuntu (`sysname == "Linux"`), replacing macOS-only `system_profiler` detection with dynamic `(sysname, machine)` mapping.
- Added a fast-fail native-Windows guard (`Sys.info()[["sysname"]] == "Windows"`) that stops immediately with WSL2 Ubuntu setup instructions, plus non-blocking WSL diagnostics warning on WSL1 or Windows NTFS (`/mnt/*`) prefixes.
- Standardized fresh Conda installations on per-user Miniforge3 (`~/miniforge3`) while reusing existing `~/miniforge3`, `~/miniconda3`, `~/mambaforge`, or `PATH` installations.
- Isolated course CLI tools (`hisat2`, `samtools`, `bowtie2`, `bwa`, `wget`) in a dedicated `biol4315` environment solved in a single batch with `--override-channels -c conda-forge -c bioconda` and an environment-local `.condarc` (`channel_priority: strict`), dropping the slow `base` `conda update --all` step.
- Added idempotent `~/.Renviron` `PATH` persistence (respecting `R_ENVIRON_USER`) using managed marker blocks with OS-aware ordering (prepend on macOS, append on Linux/WSL2; never sets `LD_LIBRARY_PATH`), immediate live session `PATH` updates, and conditional `<prefix>/bin/conda init <shell>` support.
- Added optional parameters to `conda_whats_installed(prefix = NULL, env_name = "biol4315", renviron_path = NULL, update_shell_rc = TRUE)` and adopted a uniform structured return schema (`list(ok, platform, conda, env, path, shell_init, r_packages)`).
- Fixed R package installation status checks, added Ubuntu `VERSION_CODENAME`-aware Posit Package Manager (`p3m.dev`) CRAN and `BioC_mirror` binary mirror detection with a 5-second HTTP HEAD probe and `https://cloud.r-project.org` fallback, and restored all modified `options()` via `on.exit()`.
- Replaced `devtools` with lightweight `remotes` in `Imports`, completed `DESCRIPTION` metadata (`stats`, `utils`, `Suggests`, `URL`, `BugReports`, `SystemRequirements`), and updated documentation and `README.md` with cross-platform setup guides (including Linux/WSL2 Ubuntu system prerequisites and the Windows WSL2 R 4.6+ & RStudio Server Open Source workflow).

# Biol4315setup 0.1.1

- Added support for Apple Silicon Macs (arm64) in `conda_dl()`, package now supports both intel and apple silicone Macs
- Minor path verification bugfixes
- Updated README with Conda usage tips
