#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"
IMAGE="rocker/r-ver:4.6"

# Avoid non-interactive macOS Docker Desktop credential helper hangs when pulling public images.
EPHEMERAL_DOCKER_CONFIG=""
if [[ -z "${DOCKER_CONFIG:-}" ]]; then
  EPHEMERAL_DOCKER_CONFIG="$(mktemp -d)"
  printf '{}' > "${EPHEMERAL_DOCKER_CONFIG}/config.json"
  export DOCKER_CONFIG="${EPHEMERAL_DOCKER_CONFIG}"
  trap 'rm -rf "${EPHEMERAL_DOCKER_CONFIG}"' EXIT
fi

MODE="full"
PLATFORM="both"

usage() {
  cat <<'EOF'
Usage: tools/docker-verify.sh [--smoke | --full] [--platform <linux/arm64|linux/amd64|both>]

Modes:
  --smoke     Phase 3b smoke check (container boot, apt deps, D4 p3m.dev checks, D6 Rbowtie/QuasR on arm64)
  --full      Full fresh-install integration test from zero Conda state (default)

Options:
  --platform  Target Docker platform: linux/arm64, linux/amd64, or both (default: both)
  -h, --help  Show this help message
EOF
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --smoke)
      MODE="smoke"
      shift
      ;;
    --full)
      MODE="full"
      shift
      ;;
    --platform)
      if [[ $# -lt 2 ]]; then
        echo "Error: --platform requires an argument." >&2
        exit 2
      fi
      PLATFORM="$2"
      shift 2
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Error: Unknown argument: $1" >&2
      usage >&2
      exit 2
      ;;
  esac
done

case "$PLATFORM" in
  linux/arm64|linux/amd64)
    PLATFORMS=("$PLATFORM")
    ;;
  both)
    PLATFORMS=("linux/arm64" "linux/amd64")
    ;;
  *)
    echo "Error: Invalid --platform '$PLATFORM'. Must be linux/arm64, linux/amd64, or both." >&2
    exit 2
    ;;
esac

APT_PACKAGES=(
  build-essential gfortran pkg-config cmake git curl ca-certificates
  libcurl4-openssl-dev libssl-dev libxml2-dev libgit2-dev
  zlib1g-dev libbz2-dev liblzma-dev libdeflate-dev libpcre2-dev libicu-dev
  libsqlite3-dev libblas-dev liblapack-dev libglpk-dev libgmp-dev libgsl-dev
  libfontconfig1-dev libharfbuzz-dev libfribidi-dev libfreetype6-dev
  libpng-dev libtiff-dev libjpeg-dev libcairo2-dev pandoc
)

run_smoke() {
  local plat="$1"
  echo "================================================================"
  echo "Running Docker --smoke on platform: ${plat} (image: ${IMAGE})"
  echo "================================================================"

  docker run --rm -i --platform "${plat}" "${IMAGE}" bash -s -- "${APT_PACKAGES[*]}" <<'CONTAINER_EOF'
set -euo pipefail
APT_PKGS="$1"

echo "--- [1] System & R info ---"
uname -a
echo "uname -m: $(uname -m)"
grep -E '^(NAME|VERSION|VERSION_CODENAME)=' /etc/os-release || true
OS_CODENAME="$(. /etc/os-release && echo "${VERSION_CODENAME:-noble}")"
echo "Detected OS_CODENAME: ${OS_CODENAME}"
Rscript --version
Rscript --no-save --no-restore -e 'cat("R.version.string:", R.version.string, "\nplatform:", R.version$platform, "\narch:", R.version$arch, "\nos:", R.version$os, "\n")'

echo "--- [2] Install audited Ubuntu apt prerequisites ---"
export DEBIAN_FRONTEND=noninteractive
apt-get update
# shellcheck disable=SC2086
apt-get install -y --no-install-recommends ${APT_PKGS}
rm -rf /var/lib/apt/lists/*

echo "--- [3] Verify curl & non-interactive execution ---"
curl --version | head -n 2

echo "--- [4] D4: p3m.dev CRAN & BioC_mirror empirical checks ---"
OS_CODENAME="${OS_CODENAME}" Rscript --no-save --no-restore -e '
  codename <- Sys.getenv("OS_CODENAME", unset = "noble")
  ua <- sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"]))
  options(HTTPUserAgent = ua)
  cat("HTTPUserAgent:", ua, "\n")
  cat("OS_CODENAME:", codename, "\n")

  test_lib <- "/tmp/r-smoke-lib"
  dir.create(test_lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(test_lib, .libPaths()))

  cran_repo <- sprintf("https://p3m.dev/cran/__linux__/%s/latest", codename)
  options(repos = c(CRAN = cran_repo))
  cat("\n[CRAN] Testing matching OS repo:", cran_repo, "\n")
  ap_cran <- available.packages(repos = cran_repo)
  cat("[CRAN] available.packages count:", nrow(ap_cran), "\n")

  t0 <- proc.time()[["elapsed"]]
  install.packages("jsonlite", lib = test_lib, repos = cran_repo)
  t1 <- proc.time()[["elapsed"]]
  cat(sprintf("[CRAN] jsonlite install elapsed: %.2fs\n", t1 - t0))
  desc_j <- packageDescription("jsonlite", lib.loc = test_lib)
  cat("[CRAN] jsonlite Built:", desc_j$Built, "\n")

  install.packages("BiocManager", lib = test_lib, repos = cran_repo)
  cat("[BiocManager] version():", as.character(BiocManager::version()), "\n")

  bioc_ver <- as.character(BiocManager::version())
  probe_urls <- c(
    "https://p3m.dev/cran/__linux__/noble/latest/src/contrib/PACKAGES.rds",
    sprintf("https://p3m.dev/cran/__linux__/%s/latest/src/contrib/PACKAGES.rds", codename),
    "https://p3m.dev/bioconductor/config.yaml",
    sprintf("https://p3m.dev/bioconductor/packages/%s/bioc/src/contrib/PACKAGES.rds", bioc_ver),
    sprintf("https://p3m.dev/bioconductor/__linux__/noble/latest/packages/%s/bioc/src/contrib/PACKAGES.rds", bioc_ver),
    sprintf("https://p3m.dev/bioconductor/__linux__/%s/latest/packages/%s/bioc/src/contrib/PACKAGES.rds", codename, bioc_ver),
    sprintf("https://p3m.dev/bioconductor/packages/%s/bioc/__linux__/noble/src/contrib/PACKAGES.rds", bioc_ver),
    sprintf("https://p3m.dev/bioconductor/__linux__/noble/%s/src/contrib/PACKAGES.rds", bioc_ver)
  )
  cat("\n[HTTP probes with R HTTPUserAgent]\n")
  for (u in unique(probe_urls)) {
    cmd <- sprintf("curl -sSL -o /dev/null -w \"%%{http_code} %%{content_type} %%{url_effective}\" -A %s %s", shQuote(ua), shQuote(u))
    res <- system(cmd, intern = TRUE)
    cat(sprintf("  %s => %s\n", u, res))
  }

  # Compare BioC_mirror = https://p3m.dev/bioconductor vs https://p3m.dev/bioconductor/__linux__/<codename>/latest
  lib_src <- "/tmp/r-smoke-bioc-plain"
  dir.create(lib_src, recursive = TRUE, showWarnings = FALSE)
  options(BioC_mirror = "https://p3m.dev/bioconductor")
  cat("\n[BioC] 1) BioC_mirror = https://p3m.dev/bioconductor\n")
  print(BiocManager::repositories())
  t2 <- proc.time()[["elapsed"]]
  BiocManager::install("S4Vectors", lib = lib_src, update = FALSE, ask = FALSE)
  t3 <- proc.time()[["elapsed"]]
  cat(sprintf("[BioC plain] S4Vectors install elapsed: %.2fs\n", t3 - t2))
  cat("[BioC plain] S4Vectors Built:", packageDescription("S4Vectors", lib.loc = lib_src)$Built, "\n")

  bioc_bin_mirror <- sprintf("https://p3m.dev/bioconductor/__linux__/%s/latest", codename)
  options(BioC_mirror = bioc_bin_mirror)
  cat("\n[BioC] 2) BioC_mirror =", bioc_bin_mirror, "\n")
  print(BiocManager::repositories())
  t4 <- proc.time()[["elapsed"]]
  BiocManager::install("S4Vectors", lib = test_lib, update = FALSE, ask = FALSE)
  t5 <- proc.time()[["elapsed"]]
  cat(sprintf("[BioC binary mirror] S4Vectors install elapsed: %.2fs\n", t5 - t4))
  cat("[BioC binary mirror] S4Vectors Built:", packageDescription("S4Vectors", lib.loc = test_lib)$Built, "\n")
'

echo "--- [5] D6: Rbowtie / QuasR empirical check ---"
ARCH="$(uname -m)"
if [[ "${ARCH}" == "aarch64" ]]; then
  OS_CODENAME="${OS_CODENAME}" Rscript --no-save --no-restore -e '
    codename <- Sys.getenv("OS_CODENAME", unset = "noble")
    ua <- sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"]))
    options(
      HTTPUserAgent = ua,
      repos = c(CRAN = sprintf("https://p3m.dev/cran/__linux__/%s/latest", codename)),
      BioC_mirror = sprintf("https://p3m.dev/bioconductor/__linux__/%s/latest", codename)
    )
    test_lib <- "/tmp/r-smoke-lib"
    .libPaths(c(test_lib, .libPaths()))

    t0 <- proc.time()[["elapsed"]]
    status <- tryCatch({
      BiocManager::install(c("Rbowtie", "QuasR"), lib = test_lib, update = FALSE, ask = FALSE)
      suppressPackageStartupMessages({
        library(Rbowtie, lib.loc = test_lib)
        library(QuasR, lib.loc = test_lib)
      })
      "PASS"
    }, error = function(e) {
      cat("D6 ERROR:", conditionMessage(e), "\n")
      "FAIL"
    })
    t1 <- proc.time()[["elapsed"]]
    cat(sprintf("[D6 linux/arm64] Rbowtie + QuasR status: %s (elapsed: %.2fs)\n", status, t1 - t0))
    for (pkg in c("Rbowtie", "QuasR")) {
      if (requireNamespace(pkg, lib.loc = test_lib, quietly = TRUE)) {
        cat(sprintf("[D6] %s Built: %s\n", pkg, packageDescription(pkg, lib.loc = test_lib)$Built))
      }
    }
    if (status != "PASS") {
      quit(status = 1)
    }
  '
else
  echo "Skipping D6 Rbowtie/QuasR full build on ${ARCH} (D6 targets linux/arm64); checking package availability only:"
  OS_CODENAME="${OS_CODENAME}" Rscript --no-save --no-restore -e '
    codename <- Sys.getenv("OS_CODENAME", unset = "noble")
    ua <- sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"]))
    options(
      HTTPUserAgent = ua,
      repos = c(CRAN = sprintf("https://p3m.dev/cran/__linux__/%s/latest", codename)),
      BioC_mirror = sprintf("https://p3m.dev/bioconductor/__linux__/%s/latest", codename)
    )
    test_lib <- "/tmp/r-smoke-lib"
    .libPaths(c(test_lib, .libPaths()))
    ap <- available.packages(repos = BiocManager::repositories())
    print(ap[intersect(c("Rbowtie", "QuasR"), rownames(ap)), c("Package", "Version", "Repository"), drop = FALSE])
  '
fi
echo "Docker --smoke completed successfully on ${ARCH}."
CONTAINER_EOF
}

run_full() {
  local plat="$1"
  echo "================================================================"
  echo "Running Docker --full on platform: ${plat} (image: ${IMAGE})"
  echo "Repo root: ${REPO_ROOT}"
  echo "================================================================"

  # Ensure xtrace is disabled and pass -e GITHUB_PAT without =value so the token
  # never appears in process args or logs.
  set +x
  local docker_env_args=()
  if [[ -n "${GITHUB_PAT:-}" ]]; then
    docker_env_args+=(-e GITHUB_PAT)
  fi

  docker run --rm -i --platform "${plat}" \
    ${docker_env_args[@]+"${docker_env_args[@]}"} \
    -v "${REPO_ROOT}:/pkg:ro" \
    "${IMAGE}" bash -s -- "${APT_PACKAGES[*]}" <<'CONTAINER_EOF'
set -euo pipefail
APT_PKGS="$1"

echo "--- [1] Copy /pkg -> /tmp/pkg ---"
rm -rf /tmp/pkg
mkdir -p /tmp/pkg
# Copy package files without .git/.Rproj.user (may hold OneDrive dataless placeholders) or local artifacts;
# avoid tar here because GNU tar extraction can hit ENOSYS on linux/amd64 Rosetta emulation.
for item in /pkg/* /pkg/.Rbuildignore; do
  base="$(basename "$item")"
  case "$base" in
    .git|.Rproj.user|agent-output|.DS_Store|.RData|.Rhistory) continue ;;
  esac
  if [[ -e "$item" ]]; then
    cp -r "$item" /tmp/pkg/
  fi
done

echo "--- [2] Install audited Ubuntu apt prerequisites ---"
export DEBIAN_FRONTEND=noninteractive
apt-get update
# shellcheck disable=SC2086
apt-get install -y --no-install-recommends ${APT_PKGS}
rm -rf /var/lib/apt/lists/*

echo "--- [3] Install Biol4315setup dependencies & package locally ---"
OS_CODENAME="$(. /etc/os-release && echo "${VERSION_CODENAME:-noble}")"
OS_CODENAME="${OS_CODENAME}" Rscript --no-save --no-restore -e '
  codename <- Sys.getenv("OS_CODENAME", unset = "noble")
  ua <- sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"]))
  options(
    HTTPUserAgent = ua,
    repos = c(CRAN = sprintf("https://p3m.dev/cran/__linux__/%s/latest", codename))
  )
  needed <- c("BiocManager", "curl", "remotes")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    install.packages(missing)
  }
'
R CMD INSTALL /tmp/pkg

# Under Docker Desktop x86_64 emulation on Apple Silicon, Ubuntu 26.04 GNU tar can fail
# with ENOSYS ("Function not implemented") when extracting nested paths; fall back to
# R's internal tar implementation only when /usr/bin/tar fails a quick self-test.
TAR_PROBE_DIR="$(mktemp -d)"
mkdir -p "${TAR_PROBE_DIR}/src/sub" "${TAR_PROBE_DIR}/dst"
printf 'ok\n' > "${TAR_PROBE_DIR}/src/sub/f.txt"
tar -C "${TAR_PROBE_DIR}/src" -czf "${TAR_PROBE_DIR}/p.tar.gz" .
if ! /usr/bin/tar -xf "${TAR_PROBE_DIR}/p.tar.gz" -C "${TAR_PROBE_DIR}/dst" >/dev/null 2>&1; then
  echo "Note: /usr/bin/tar failed extraction self-test under emulation; setting TAR=internal for R."
  export TAR=internal
fi
rm -rf "${TAR_PROBE_DIR}"

echo "--- [4] Fresh install from zero Conda state ---"
rm -rf /tmp/conda-test /tmp/test.Renviron /tmp/test.Renviron.run1 /tmp/run1_elapsed.txt /tmp/run2_elapsed.txt
Rscript --no-save --no-restore --no-site-file --no-init-file -e '
  t0 <- proc.time()[["elapsed"]]
  res <- Biol4315setup::conda_whats_installed(
    prefix = "/tmp/conda-test",
    renviron_path = "/tmp/test.Renviron",
    update_shell_rc = FALSE
  )
  elapsed <- proc.time()[["elapsed"]] - t0
  writeLines(sprintf("%.2f", elapsed), "/tmp/run1_elapsed.txt")
  cat(sprintf("[Benchmark] Fresh install (Run #1) elapsed: %.2fs\n", elapsed))
  if (!isTRUE(res$ok)) {
    utils::str(res)
    stop("conda_whats_installed() returned ok = FALSE")
  }
'
if [[ ! -f /tmp/test.Renviron ]]; then
  echo "Error: /tmp/test.Renviron was not created." >&2
  exit 1
fi
cp /tmp/test.Renviron /tmp/test.Renviron.run1

echo "--- [5] Idempotency rerun & byte-identical .Renviron check ---"
Rscript --no-save --no-restore --no-site-file --no-init-file -e '
  t0 <- proc.time()[["elapsed"]]
  res <- Biol4315setup::conda_whats_installed(
    prefix = "/tmp/conda-test",
    renviron_path = "/tmp/test.Renviron",
    update_shell_rc = FALSE
  )
  elapsed <- proc.time()[["elapsed"]] - t0
  writeLines(sprintf("%.2f", elapsed), "/tmp/run2_elapsed.txt")
  cat(sprintf("[Benchmark] Idempotency rerun (Run #2) elapsed: %.2fs\n", elapsed))
  if (!isTRUE(res$ok)) {
    utils::str(res)
    stop("conda_whats_installed() returned ok = FALSE")
  }
'
if ! cmp -s /tmp/test.Renviron /tmp/test.Renviron.run1; then
  echo "Error: /tmp/test.Renviron changed on idempotency rerun!" >&2
  diff -u /tmp/test.Renviron.run1 /tmp/test.Renviron || true
  exit 1
fi
echo "Idempotency check passed: /tmp/test.Renviron is byte-identical."

echo "--- [6] Fresh R session verification (R_ENVIRON_USER=/tmp/test.Renviron, no --vanilla) ---"
R_ENVIRON_USER=/tmp/test.Renviron Rscript --no-save --no-restore --no-site-file --no-init-file -e '
  path_val <- Sys.getenv("PATH")
  cat("Sys.getenv(\"PATH\"):", path_val, "\n")
  if (grepl("${PATH", path_val, fixed = TRUE)) {
    stop("Literal ${PATH found in Sys.getenv(\"PATH\")!")
  }

  tools <- c("hisat2", "samtools", "bowtie2", "bwa", "wget")
  resolved <- Sys.which(tools)
  print(resolved)
  missing_tools <- names(resolved)[!nzchar(resolved)]
  if (length(missing_tools) > 0) {
    stop("Tools not resolved on PATH: ", paste(missing_tools, collapse = ", "))
  }

  expected_bin <- normalizePath("/tmp/conda-test/envs/biol4315/bin", mustWork = TRUE)
  for (t in c("hisat2", "samtools", "bowtie2", "bwa")) {
    actual <- normalizePath(resolved[[t]], mustWork = TRUE)
    if (!startsWith(actual, paste0(expected_bin, "/"))) {
      stop(sprintf("Tool %s resolved to %s; expected inside %s", t, actual, expected_bin))
    }
  }

  conda_wget <- file.path(expected_bin, "wget")
  if (!file.exists(conda_wget)) {
    stop("Expected wget in conda env at: ", conda_wget)
  }
  cat("All PATH and Sys.which assertions passed!\n")
'
RUN1_ELAPSED="$(cat /tmp/run1_elapsed.txt)"
RUN2_ELAPSED="$(cat /tmp/run2_elapsed.txt)"
echo "=== Benchmark Timing Summary ($(uname -m), independent of apt-get/boot) ==="
echo "Fresh install (Run #1) elapsed: ${RUN1_ELAPSED}s"
echo "Idempotency rerun (Run #2) elapsed: ${RUN2_ELAPSED}s"
echo "Docker --full completed successfully on $(uname -m)."
CONTAINER_EOF
}

for p in "${PLATFORMS[@]}"; do
  if [[ "$MODE" == "smoke" ]]; then
    run_smoke "$p"
  else
    run_full "$p"
  fi
done
