# Biol4315setup 0.3.0

- Added bounded `options(Ncpus = ...)` parallelization (`D8`) for CRAN and Bioconductor package installations via `resolve_ncpus()`: automatically computes `max(1L, min(cpu_cap, mem_cap, 4L))` using physical/cgroup CPU cores minus 1-core headroom (`max(1L, effective_cores - 1L)`), available system/cgroup RAM reserving 2 GiB for the OS/IDE plus 2 GiB per worker (`max(1L, floor((mem_gb - 2) / 2))`), and a global ceiling of `4L`; preserves any pre-configured `getOption("Ncpus")`, clamps to `1L` when parallel `MAKEFLAGS` or Makevars (`R_MAKEVARS_USER`/`~/.R/Makevars`) `-j` flags are active, supports `ncpus = 1L` sequential troubleshooting mode, and restores `options(Ncpus)` on exit alongside all modified R options.
- Optimized GitHub `compgenomr/compGenomRData` installation with `build = FALSE` (bypassing `R CMD build` tarball re-compression while preserving identical installed contents and all 73 `inst/extdata` files) and raised the package download timeout floor to `1800` seconds.
- Skipped Posit Package Manager (`p3m.dev`) HTTP HEAD probes on full idempotency reruns when all required R packages are already installed.
- Added two-tier plain-newline `message()` progress reporting (`D9`): coarse `[Step 1/6]`--`[Step 6/6]` stage banners, counted missing/total package notices, upfront long-running notices, and elapsed-time summaries (`done in XX.Xs`) with zero carriage returns (`\r`) or ANSI escape sequences.
- Added optional parameters `ncpus = NULL` and `show_progress = TRUE` to `conda_whats_installed()`, preserving backward-compatible zero-argument invocation and the structured `v0.2.0` return schema (`list(ok, platform, conda, env, path, shell_init, r_packages)`).
- Added base `parallel` to `DESCRIPTION` `Imports` (zero new external dependencies).
- Verified performance improvements across isolated fresh-install benchmarks:
  - Paired same-session macOS (`osx-arm64`) fresh install: `285.26s` -> `212.33s` (`-25.6%`); idempotency Run #2: `10.68s` -> `9.62s`.
  - Docker `linux/amd64` (`rocker/r-ver:4.6`, Rosetta): total container wall time `592s` -> `431s` (`-27.2%`); internal Run #1 `342.64s`, Run #2 `1.43s`.
  - Docker `linux/arm64` (`rocker/r-ver:4.6`): internal Run #1 `181.12s`, Run #2 `0.62s`.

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
