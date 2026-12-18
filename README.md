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

> **Why is native Windows R not supported?** Bioconda bioinformatics tools (`hisat2`, `samtools`, `bowtie2`, `bwa`) are not distributed for `win-64`. If you run `conda_whats_installed()` in native Windows R, it stops immediately with step-by-step WSL2 Ubuntu setup instructions.

---

## Linux & Windows (WSL2 Ubuntu) Prerequisites

macOS users can skip directly to [Installation](#installation).

### 1. Windows Users: Install WSL2 Ubuntu First

Open **PowerShell as Administrator** and run:

```powershell
wsl --install -d Ubuntu-24.04
```

Restart if prompted, launch **Ubuntu**, and create your Linux username and password. Keep your Conda installation and course project files inside your Linux `ext4` home directory (`~/`) — **not** under `/mnt/c/...`, where Windows NTFS I/O is 10–50x slower and breaks Conda POSIX symlinks and permissions.

### 2. Install Ubuntu System Libraries (Ubuntu 24.04 / 22.04)

Inside your Linux or WSL2 Ubuntu terminal, install R (4.6+) and the required system libraries:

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

---

## Installation

Install `Biol4315setup` from GitHub using `remotes` (run inside your macOS R session, Linux R session, or WSL2 Ubuntu R session):

```r
install.packages("remotes")
remotes::install_github("idohatam/Biol4315setup")
```

---

## Setting Up the Computational Environment

The package provides a single exported function, `conda_whats_installed()`, which orchestrates the entire setup workflow:

1. **Detects OS & architecture** (`osx-arm64`, `osx-x86_64`, `linux-64`, `linux-aarch64`) and stops immediately with WSL2 guidance on native Windows.
2. **Detects or installs Miniforge3**: reuses an existing `~/miniforge3`, `~/miniconda3`, `~/mambaforge`, or `conda` on `PATH` if present, or performs a per-user **Miniforge3** installation into `~/miniforge3` without admin privileges.
3. **Creates the dedicated `biol4315` Conda environment**: installs the 5 core CLI tools (`hisat2`, `samtools`, `bowtie2`, `bwa`, `wget`) using `--override-channels -c conda-forge -c bioconda` and writes an environment-local `.condarc` (`channel_priority: strict`).
4. **Persists `PATH` for RStudio/Positron**: writes an idempotent managed block to `~/.Renviron` (prepending on macOS and appending on Linux/WSL2 so Conda toolchains do not interfere with Linux R package compilation; `LD_LIBRARY_PATH` is never set) and updates the active R session `PATH` immediately.
5. **Initializes your terminal shell**: runs `conda init` for `zsh` (macOS) or `bash` (Linux/WSL2) when `update_shell_rc = TRUE` so `conda activate biol4315` works in new terminals.
6. **Installs course R packages**: installs missing CRAN, Bioconductor, and GitHub (`compgenomr/compGenomRData`) packages. On supported Ubuntu releases, automatically probes Posit Package Manager (`p3m.dev`) for precompiled binary CRAN and Bioconductor packages (falling back to `https://cloud.r-project.org` if unreachable).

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
  update_shell_rc = TRUE  # Set FALSE to skip `conda init` shell rc edits
)
```

It returns a structured named list containing:
- `report$ok`: single logical summary (`TRUE` when every stage succeeded).
- `report$platform`: detected OS/architecture metadata (including `subdir`, `path_order`, and `wsl` diagnostics).
- `report$conda`, `report$env`, `report$path`, `report$shell_init`, `report$r_packages`: per-stage structured results (`ok`, `status`, paths/installed/failed details, and `message`).

---

## Troubleshooting

- **Tools not found in RStudio / Positron after first run:** Restart your R session so `~/.Renviron` is loaded cleanly, then check `Sys.which(c("hisat2", "samtools", "bowtie2", "bwa", "wget"))` or re-run `conda_whats_installed()`.
- **Using CLI tools in the Terminal:** Open a new terminal window and activate the course environment with:
  ```bash
  conda activate biol4315
  ```
- **WSL2 `/mnt/c/...` warning:** If you see a warning that your Conda prefix targets a Windows NTFS mount (`/mnt/...`), re-run setup using a Linux `ext4` path such as `prefix = "~/miniforge3"`.
- **WSL1 warning:** If WSL1 is detected, upgrade your distro from PowerShell with `wsl --set-version Ubuntu-24.04 2`.
- **Linux / WSL2 R package compilation failure:** Ensure you ran the full Ubuntu `sudo apt-get install` prerequisite command above and re-run `conda_whats_installed()`; `report$r_packages$all_failed` lists any packages that still need attention.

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
