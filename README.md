# Biol4315setup: Setup for Langara's BIOL 4315 Lab Environment

The `Biol4315setup` package automates the setup of the computational environment for Langara College's BIOL 4315 *Nucleic Acid Omics* course. It installs or reuses **Miniforge3/Conda**, creates a dedicated **`biol4315`** Bioconda environment with required command-line bioinformatics tools, configures persistent `PATH` integration in `~/.Renviron` for RStudio/Positron, and installs all required CRAN, Bioconductor, and GitHub R packages.

---

## Supported Platforms

| Platform | Architecture | Conda Subdir | Status |
| :--- | :--- | :--- | :--- |
| **macOS** (T450 M4 iMacs & personal Macs) | Apple Silicon (`arm64`) | `osx-arm64` | Full support |
| **macOS** | Intel (`x86_64`) | `osx-x86_64` | Full support |
| **Linux** (Ubuntu 24.04 / 22.04 and compatible distros) | `x86_64`, `aarch64` | `linux-64`, `linux-aarch64` | Full support |
| **Windows via WSL2 Ubuntu** | `x86_64`, `aarch64` | `linux-64`, `linux-aarch64` | Full support |
| **Native Windows R** | Any | *Unsupported* | Stops gracefully with WSL2 Ubuntu instructions |

> **Why is native Windows R not supported?** Bioconda bioinformatics tools (`hisat2`, `samtools`, `bowtie2`, `bwa`) are not distributed for `win-64`. If you run `conda_whats_installed()` in native Windows R (including **native Windows RStudio Desktop**, which cannot connect to WSL2), it stops immediately with step-by-step WSL2 Ubuntu setup instructions. On **native Linux**, RStudio Desktop works directly with `Biol4315setup`.

---

## Linux & Windows (WSL2 Ubuntu) Prerequisites

macOS users (T450 lab iMacs and personal Macs) can skip directly to [Installation](#installation).

- **Native Linux users:** Native Linux **RStudio Desktop** works directly with `Biol4315setup`. Complete Steps 2 and 3 below, then jump to [Installation](#installation).
- **Windows users:** Native Windows **RStudio Desktop cannot connect to WSL2** and will trigger the native-Windows guard. For BIOL 4315 on Windows, the recommended IDE is the free **RStudio Server Open Source Edition** (AGPLv3) running inside WSL2 Ubuntu and opened in Chrome or Edge at `http://localhost:8787` — giving you the same RStudio interface used in the T450 lab. *(Already have **Positron** or **VS Code** installed on Windows? You can use either instead via the **Remote-WSL** extension attached to `Ubuntu-24.04`, and skip Step 4 below.)*

### 1. Windows Users: Install WSL2 Ubuntu 24.04 First

Open **PowerShell as Administrator** and run:

```powershell
wsl --install -d Ubuntu-24.04
```

Restart Windows if prompted, launch the **Ubuntu** app from the Start menu, and create your Linux username and password (remember these — you will use them to sign in to RStudio Server). Keep your Conda installation, R projects, and **FASTQ/analysis folders** inside your Linux `ext4` home directory (e.g., `~/biol4315/...`) — **not** under `/mnt/c/...`, where Windows NTFS I/O is 10–50x slower and breaks Conda POSIX symlinks and permissions.

### 2. Install R 4.6+ from CRAN (Ubuntu 24.04 / 22.04)

Ubuntu's default `apt` repository ships an older version of R. Inside your Linux or WSL2 Ubuntu terminal, add CRAN's official Ubuntu repository (`noble-cran40` on Ubuntu 24.04) and install **R 4.6+** (`r-base` and `r-base-dev`):

```bash
sudo apt-get update -qq
sudo apt-get install -y --no-install-recommends software-properties-common dirmngr wget ca-certificates

# Add CRAN's official Ubuntu signing key (Michael Rutter)
wget -qO- https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | \
  sudo tee /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc > /dev/null

# Optional: verify key fingerprint matches E298A3A825C0D65DFD57CBB651716619E084DAB9
gpg --show-keys /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc

# Add the CRAN repository for your Ubuntu release (e.g., noble-cran40 on Ubuntu 24.04)
sudo add-apt-repository -y "deb https://cloud.r-project.org/bin/linux/ubuntu $(lsb_release -cs)-cran40/"

# Install R and development headers
sudo apt-get update
sudo apt-get install -y --no-install-recommends r-base r-base-dev

# Confirm R 4.6+ is installed
R --version
```

> **Important — do NOT run `sudo R`:** Always start R as your normal Ubuntu user (or inside RStudio Server). Running `sudo R` installs packages as `root` into system directories and causes permission errors during coursework.

### 3. Install Ubuntu System Libraries (Ubuntu 24.04 / 22.04)

Inside your Linux or WSL2 Ubuntu terminal, install the system libraries required by the course's CRAN and Bioconductor packages:

```bash
sudo apt-get update && sudo apt-get install -y \
  build-essential gfortran pkg-config cmake git curl ca-certificates \
  libcurl4-openssl-dev libssl-dev libxml2-dev libgit2-dev \
  zlib1g-dev libbz2-dev liblzma-dev libdeflate-dev libpcre2-dev libicu-dev \
  libsqlite3-dev libblas-dev liblapack-dev libglpk-dev libgmp-dev libgsl-dev \
  libfontconfig1-dev libharfbuzz-dev libfribidi-dev libfreetype6-dev \
  libpng-dev libtiff-dev libjpeg-dev libcairo2-dev pandoc
```

*(Optional: if you plan to run `fastqcr::fastqc()` directly from R, also install `default-jre` and FastQC; parsing existing FastQC reports does not require Java or FastQC.)*

### 4. Windows Users: Install Free RStudio Server Open Source Edition (Recommended)

Inside your WSL2 Ubuntu terminal, download and install the free **RStudio Server Open Source Edition** (AGPLv3) `.deb` package:

1. Open [Posit's RStudio Server download page](https://posit.co/download/rstudio-server/) and select **Ubuntu / Debian**.
2. Copy the current `.deb` download URL from the page and replace `<RSTUDIO_SERVER_DEB_URL>` below (`curl -fLO` uses `-f` so `curl` fails cleanly on HTTP 404 instead of saving an HTML error page as a `.deb` file):

```bash
curl -fLO <RSTUDIO_SERVER_DEB_URL>
sudo apt-get install -y ./rstudio-server-*.deb
rm -f rstudio-server-*.deb
```

> **Windows on ARM (`arm64` / `aarch64`) note:** Posit officially ships `amd64`-only stable open-source `.deb` builds on [posit.co/download/rstudio-server](https://posit.co/download/rstudio-server/). If `uname -m` returns `aarch64` in WSL2 (for example, on a Snapdragon/ARM64 Windows laptop), skip the `amd64` `.deb` install above and use **WSL2 terminal R** (`R`) or **Positron / VS Code** with the **Remote-WSL** extension attached to `Ubuntu-24.04`.

### 5. First-Time Launch & Daily WSL2 Workflow

1. **Start and verify RStudio Server:** WSL2 with `systemd` enabled normally starts RStudio Server automatically once Ubuntu is running, or you can start/verify it manually in the Ubuntu terminal:
   ```bash
   sudo rstudio-server start
   sudo rstudio-server status
   ```
2. **Open RStudio in your browser:** Visit **`http://localhost:8787`** in Chrome or Edge and **bookmark it** for daily coursework.
3. **Sign in:** Enter the **Ubuntu username and password** you created when you first launched WSL2 Ubuntu (not your Windows login or PIN).
4. **After a Windows reboot:** Open the **Ubuntu** app from the Start menu first to wake WSL2, then open your `http://localhost:8787` bookmark (if the page does not load right away, run `sudo rstudio-server start` in the Ubuntu terminal).
5. **Keep course data on Linux `ext4`:** Store Conda (`~/miniforge3`), R projects, and **FASTQ/analysis folders** inside your Ubuntu home directory (e.g., `~/biol4315/...`), **not** under `/mnt/c/...`.
6. **Move files between Windows and WSL2:** Either use RStudio's **Files** pane (**Upload** to copy files into WSL2; **More → Export** to download files to Windows) or browse your Ubuntu home directory directly in **Windows Explorer** at:
   ```text
   \\wsl$\Ubuntu-24.04\home\<user>\
   ```
   *(Replace `<user>` with your Ubuntu username.)*

---

## Installation

Install `Biol4315setup` directly from its pinned GitHub release archive tarball using `remotes::install_url()` (avoiding unauthenticated GitHub API rate limits on shared campus Wi-Fi; run inside your macOS RStudio/R session, native Linux RStudio/R session, or WSL2 Ubuntu **RStudio Server** at `http://localhost:8787` — never under `sudo R`):

```r
install.packages("remotes")
remotes::install_url(
  "https://github.com/idohatam/Biol4315setup/archive/refs/tags/v0.3.0.tar.gz",
  upgrade = "never",
  build = FALSE
)
```

---

## Setting Up the Computational Environment

The package provides a single exported function, `conda_whats_installed()`, which orchestrates the entire setup workflow:

1. **Detects OS & architecture** (`osx-arm64`, `osx-x86_64`, `linux-64`, `linux-aarch64`) and stops immediately with WSL2 guidance on native Windows.
2. **Detects or installs Miniforge3**: reuses an existing `~/miniforge3`, `~/miniconda3`, `~/mambaforge`, or `conda` on `PATH` if present, or performs a per-user **Miniforge3** installation into `~/miniforge3` without admin privileges.
3. **Creates the dedicated `biol4315` Conda environment**: installs the 5 core CLI tools (`hisat2`, `samtools`, `bowtie2`, `bwa`, `wget`) using `--override-channels -c conda-forge -c bioconda` and writes an environment-local `.condarc` (`channel_priority: strict`).
4. **Persists `PATH` for RStudio/Positron**: writes an idempotent managed block to `~/.Renviron` (prepending on macOS and appending on Linux/WSL2 so Conda toolchains do not interfere with Linux R package compilation; `LD_LIBRARY_PATH` is never set) and updates the active R session `PATH` immediately.
5. **Initializes your terminal shell**: runs `conda init` for `zsh` (macOS) or `bash` (Linux/WSL2) when `update_shell_rc = TRUE` so `conda activate biol4315` works in new terminals.
6. **Installs course R packages**: installs missing CRAN and Bioconductor packages using bounded `options(Ncpus = ...)` parallel workers (up to `4L`, automatically respecting CPU/cgroup/RAM limits and `MAKEFLAGS`), and installs `compGenomRData` from a pinned direct GitHub CDN archive tarball via `remotes::install_url(..., upgrade = "never", build = FALSE)` (avoiding unauthenticated GitHub API rate limits on shared campus NATs, with optional `BIOL4315_COMPGENOMRDATA_URL` environment variable override for local lab tarballs or alternate mirrors). On supported Ubuntu releases, automatically probes Posit Package Manager (`p3m.dev`) for precompiled binary CRAN and Bioconductor packages when packages are missing (skipping the probe when all required R packages are already installed, and emitting a visible warning if a probe fails and falls back to `https://cloud.r-project.org` or default Bioconductor source builds).

During execution, `conda_whats_installed()` prints plain-newline progress notices via `message()` (`[Step 1/6]`–`[Step 6/6]` stage banners, counted package summaries, and elapsed-time notices such as `done in XX.Xs`, with zero carriage returns or ANSI escape codes). Pass `show_progress = FALSE` to silence informational progress notices while keeping warnings and errors intact.

The setup is **idempotent**: if interrupted, re-running `conda_whats_installed()` resumes cleanly without duplicating `.Renviron` lines or reinstalling completed tools and packages.

```r
library(Biol4315setup)

# Run the full setup with default per-user locations
report <- conda_whats_installed()
report$ok
```

### Optional Parameters & Return Value

For advanced or isolated runs, `conda_whats_installed()` accepts optional parameters:

```r
report <- conda_whats_installed(
  prefix = NULL,          # Explicit Conda root prefix (default: probe ~/miniforge3, etc.)
  env_name = "biol4315",  # Dedicated Conda environment name
  renviron_path = NULL,   # Override target .Renviron path (default: R_ENVIRON_USER or ~/.Renviron)
  update_shell_rc = TRUE, # Set FALSE to skip `conda init` shell rc edits
  ncpus = NULL,           # Bounded parallel workers for R package installs (NULL = auto <= 4L; 1L = sequential)
  show_progress = TRUE    # Emit [Step 1/6]-[Step 6/6] plain-newline progress & elapsed-time notices via message()
)
```

- **`ncpus = NULL`**: preserves any pre-configured `getOption("Ncpus")`, or automatically selects a bounded worker count (`<= 4L`) based on available CPU/cgroup cores (leaving 1 core headroom), system/cgroup RAM (reserving 2 GiB + 2 GiB/worker), and active `MAKEFLAGS`/Makevars `-j` settings. Pass `ncpus = 1L` for unconditional sequential installs; all modified R `options()` (including `Ncpus`) are restored on exit.
- **`show_progress = TRUE`**: controls plain-newline `[Step 1/6]`–`[Step 6/6]` stage banners, counted package notices, and elapsed-time summaries emitted via `message()`. Setting `show_progress = FALSE` silences informational progress notices without suppressing warnings or errors or changing the returned `report`.

It returns a structured named list containing:
- `report$ok`: single logical summary (`TRUE` when every stage succeeded).
- `report$platform`: detected OS/architecture metadata (including `subdir`, `path_order`, and `wsl` diagnostics).
- `report$conda`, `report$env`, `report$path`, `report$shell_init`, `report$r_packages`: per-stage structured results (`ok`, `status`, paths/installed/failed details, and `message`).

---

## Troubleshooting

- **`http://localhost:8787` not loading after a Windows reboot:** WSL2 stops when Windows restarts. Open the **Ubuntu** app from the Start menu to wake WSL2, then run `sudo rstudio-server start` (and verify with `sudo rstudio-server status`) before refreshing `http://localhost:8787`.
- **Login rejected at `http://localhost:8787`:** RStudio Server authenticates against your Linux account inside WSL2. Sign in with the **Ubuntu username and password** you created on first WSL2 launch — not your Windows login or PIN.
- **Tools not found in RStudio / Positron after first run:** Restart your R session so `~/.Renviron` is loaded cleanly, then check `Sys.which(c("hisat2", "samtools", "bowtie2", "bwa", "wget"))` or re-run `conda_whats_installed()`.
- **Using CLI tools in the Terminal:** Open a new terminal window and activate the course environment with:
  ```bash
  conda activate biol4315
  ```
- **WSL2 `/mnt/c/...` warning:** If you see a warning that your Conda prefix targets a Windows NTFS mount (`/mnt/...`), re-run setup using a Linux `ext4` path such as `prefix = "~/miniforge3"`.
- **WSL1 warning:** If WSL1 is detected, upgrade your distro from PowerShell with `wsl --set-version Ubuntu-24.04 2`.
- **Linux / WSL2 R package compilation failure:** Ensure you ran the full Ubuntu `sudo apt-get install` prerequisite command above and re-run `conda_whats_installed()`; `report$r_packages$all_failed` lists any packages that still need attention.
- **Debugging failed source builds or running on low-RAM laptops:** Run `conda_whats_installed(ncpus = 1L)` to force deterministic single-threaded CRAN/Bioconductor installation output and reduce peak compilation memory usage.

---

## Expanding Conda: Installing Additional Tools

Conda allows you to install additional bioinformatics tools needed during the course (as long as a build exists on `conda-forge` or `bioconda`). To keep dependencies clean, avoid installing extra tools into `base`; instead, activate `biol4315` or create a separate virtual environment for specialized tools.

### Step 1: Ensure Conda Is Activated in Your Terminal

Open a terminal and check whether `conda` is available. To activate the course environment:

```bash
conda activate biol4315
```

If `conda` is not recognized in your terminal yet, initialize it once and reload your shell configuration:

```bash
# macOS (zsh)
~/miniforge3/bin/conda init zsh
source ~/.zshrc

# Linux / WSL2 (bash)
~/miniforge3/bin/conda init bash
source ~/.bashrc
```

> **Note:** On macOS, if your account is running `bash` instead of `zsh`, replace `zsh` with `bash` (and `~/.zshrc` with `~/.bash_profile`).

### Step 2: Create a Dedicated Environment for Extra Tools (Recommended)

Creating a separate Conda virtual environment avoids dependency conflicts between bioinformatics tools. For example, the long-read assembler `flye` requires specific Python versions (3.9–3.12):

```bash
conda create -n flye-env -c conda-forge -c bioconda python=3.10 flye=2.9.6
conda activate flye-env
flye -h
```

- `-n flye-env` names the new virtual environment `flye-env`.
- `-c conda-forge -c bioconda` specifies the channels to search.
- `python=3.10` and `flye=2.9.6` pin compatible versions.

### Step 3: Switch Between Environments

To leave `flye-env`:

```bash
conda deactivate
```

To switch back to the course environment or `flye-env` later:

```bash
conda activate biol4315
# or
conda activate flye-env
```

---

## Reporting Issues

If you experience any issues during setup, please:

- Open an issue on the [GitHub Issues page](https://github.com/idohatam/Biol4315setup/issues)
- Or email the course instructor directly.
