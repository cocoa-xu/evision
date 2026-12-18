#!/usr/bin/env bash
#
# Evision Hex.pm release preparation and publish script.
#
# Works on macOS and Linux. Downloads the full x86_64-linux-gnu contrib + CUDA
# precompiled bindings so ExDoc includes all contrib and CUDA modules, fetches
# all precompiled SHA-256 checksums into checksum.exs and checksum.erl, builds
# docs, and validates the Hex package contents.
#
# Usage:
#   ./do_release.sh            Prepare checksums, full docs, and verify package
#   ./do_release.sh --publish  Prepare, verify, and run `mix hex.publish`
set -euo pipefail

PUBLISH=false

usage() {
  cat <<'EOF'
Usage: ./do_release.sh [--publish] [--help]

Options:
  --publish  Run `mix hex.publish` after preparing checksums and docs.
  -h, --help Show this help message.

Environment overrides:
  DOCS_TARGET            Precompiled target used for docs (default: x86_64-linux-gnu)
  EVISION_CUDA_VERSION   CUDA major version for docs bundle (default: 12)
  EVISION_CUDNN_VERSION  cuDNN major version for docs bundle (default: 9)
  NIF_VERSION            Precompiled NIF version (default: 2.16)
  CACHE_DIR              Directory to cache downloaded tarball (default: $TMPDIR or /tmp)
EOF
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --publish)
      PUBLISH=true
      shift
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      usage >&2
      exit 1
      ;;
  esac
done

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "${SCRIPT_DIR}"

require_cmd() {
  if ! command -v "$1" >/dev/null 2>&1; then
    echo "Missing required command: $1" >&2
    exit 1
  fi
}

sha256_file() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | awk '{print $1}'
  elif command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" | awk '{print $1}'
  else
    echo "Missing required command: sha256sum or shasum" >&2
    exit 1
  fi
}

require_cmd mix
require_cmd curl
require_cmd tar
require_cmd awk
require_cmd sed

if [ ! -f mix.exs ] || [ ! -f src/evision.app.src ]; then
  echo "Please run this script from the evision repository root." >&2
  exit 1
fi

EVISION_VERSION="$(sed -n 's/^[[:space:]]*def version, do: "\([^"]*\)"[[:space:]]*$/\1/p' mix.exs)"
APP_SRC_VERSION="$(sed -n 's/^[[:space:]]*{vsn,[[:space:]]*"\([^"]*\)"[[:space:]]*},[[:space:]]*$/\1/p' src/evision.app.src)"

if [ -z "${EVISION_VERSION}" ]; then
  echo "Failed to parse version from mix.exs" >&2
  exit 1
fi

if [ "${EVISION_VERSION}" != "${APP_SRC_VERSION}" ]; then
  echo "Version mismatch: mix.exs=${EVISION_VERSION}, src/evision.app.src=${APP_SRC_VERSION}" >&2
  exit 1
fi

DOCS_TARGET="${DOCS_TARGET:-x86_64-linux-gnu}"
EVISION_CUDA_VERSION="${EVISION_CUDA_VERSION:-12}"
EVISION_CUDNN_VERSION="${EVISION_CUDNN_VERSION:-9}"
NIF_VERSION="${NIF_VERSION:-2.16}"
CACHE_DIR="${CACHE_DIR:-${TMPDIR:-/tmp}}"
CACHE_DIR="${CACHE_DIR%/}"

TARBALL_FILENAME="evision-nif_${NIF_VERSION}-${DOCS_TARGET}-contrib-cuda${EVISION_CUDA_VERSION}-cudnn${EVISION_CUDNN_VERSION}-${EVISION_VERSION}"
TARBALL_NAME="${TARBALL_FILENAME}.tar.gz"
RELEASE_BASE_URL="https://github.com/cocoa-xu/evision/releases/download/v${EVISION_VERSION}"
TARBALL_PATH="${CACHE_DIR}/${TARBALL_NAME}"

WORK_DIR="$(mktemp -d)"
trap 'rm -rf "${WORK_DIR}"' EXIT

echo "==> Preparing evision v${EVISION_VERSION}"
echo "==> Fetching SHA-256 for ${TARBALL_NAME}"
curl -fSL "${RELEASE_BASE_URL}/${TARBALL_NAME}.sha256" -o "${WORK_DIR}/${TARBALL_NAME}.sha256"
EXPECTED_SHA256="$(awk '{print $1}' "${WORK_DIR}/${TARBALL_NAME}.sha256")"
if [ -z "${EXPECTED_SHA256}" ]; then
  echo "Failed to parse SHA-256 from ${TARBALL_NAME}.sha256" >&2
  exit 1
fi

NEED_DOWNLOAD=true
if [ -f "${TARBALL_PATH}" ]; then
  CACHED_SHA256="$(sha256_file "${TARBALL_PATH}")"
  if [ "${CACHED_SHA256}" = "${EXPECTED_SHA256}" ]; then
    echo "==> Reusing cached ${TARBALL_PATH} (sha256 verified)"
    NEED_DOWNLOAD=false
  else
    echo "==> Cached tarball checksum mismatch, re-downloading"
  fi
fi

if [ "${NEED_DOWNLOAD}" = true ]; then
  echo "==> Downloading ${TARBALL_NAME}"
  mkdir -p "${CACHE_DIR}"
  curl -fSL "${RELEASE_BASE_URL}/${TARBALL_NAME}" -o "${WORK_DIR}/${TARBALL_NAME}"
  ACTUAL_SHA256="$(sha256_file "${WORK_DIR}/${TARBALL_NAME}")"
  if [ "${ACTUAL_SHA256}" != "${EXPECTED_SHA256}" ]; then
    echo "SHA-256 mismatch for ${TARBALL_NAME}: got ${ACTUAL_SHA256}, expected ${EXPECTED_SHA256}" >&2
    exit 1
  fi
  mv "${WORK_DIR}/${TARBALL_NAME}" "${TARBALL_PATH}"
fi

echo "==> Extracting contrib + CUDA generated Elixir bindings into lib/generated"
rm -rf _build/docs/lib/evision lib/generated doc
tar -xzf "${TARBALL_PATH}" -C "${WORK_DIR}" "${TARBALL_FILENAME}/elixir_generated"
mv "${WORK_DIR}/${TARBALL_FILENAME}/elixir_generated" lib/generated

CUDA_GEN_COUNT="$(find lib/generated -maxdepth 1 -name 'evision_cuda*.ex' | wc -l | tr -d ' ')"
if [ "${CUDA_GEN_COUNT}" -eq 0 ]; then
  echo "Expected CUDA bindings in lib/generated, found none." >&2
  exit 1
fi
echo "==> Extracted ${CUDA_GEN_COUNT} CUDA binding files into lib/generated"

echo "==> Fetching Mix deps for MIX_ENV=docs"
EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs mix deps.get

echo "==> Generating checksum.exs and checksum.erl from GitHub Release v${EVISION_VERSION}"
EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs mix evision.fetch --all

if [ ! -f checksum.exs ] || [ ! -f checksum.erl ]; then
  echo "Expected checksum.exs and checksum.erl to be generated." >&2
  exit 1
fi

EXS_COUNT="$(grep -c '\.tar\.gz"' checksum.exs)"
ERL_COUNT="$(grep -c '\.tar\.gz"' checksum.erl)"
if [ "${EXS_COUNT}" -eq 0 ] || [ "${EXS_COUNT}" -ne "${ERL_COUNT}" ]; then
  echo "Checksum entry count mismatch: checksum.exs=${EXS_COUNT}, checksum.erl=${ERL_COUNT}" >&2
  exit 1
fi
if ! grep -qF "\"${TARBALL_NAME}\" => \"sha256:${EXPECTED_SHA256}\"" checksum.exs; then
  echo "checksum.exs does not contain expected entry for ${TARBALL_NAME}" >&2
  exit 1
fi
if ! grep -qF "\"${TARBALL_NAME}\" => \"sha256:${EXPECTED_SHA256}\"" checksum.erl; then
  echo "checksum.erl does not contain expected entry for ${TARBALL_NAME}" >&2
  exit 1
fi
echo "==> Verified ${EXS_COUNT} precompiled checksums in checksum.exs and checksum.erl"

echo "==> Building full ExDoc documentation (contrib + CUDA)"
EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs mix docs

if [ ! -f doc/index.html ] || [ ! -f doc/Evision.CUDA.GpuMat.html ]; then
  echo "Expected doc/index.html and doc/Evision.CUDA.GpuMat.html to exist." >&2
  exit 1
fi
CUDA_DOC_COUNT="$(find doc -maxdepth 1 -name 'Evision.CUDA.*.html' | wc -l | tr -d ' ')"
echo "==> Generated docs in doc/ (${CUDA_DOC_COUNT} Evision.CUDA.* pages)"

if [ -f .github/scripts/check-hex-package.sh ] && git rev-parse --is-inside-work-tree >/dev/null 2>&1; then
  echo "==> Checking Hex package file list"
  EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs bash .github/scripts/check-hex-package.sh
fi

if [ "${PUBLISH}" = true ]; then
  echo "==> Publishing evision v${EVISION_VERSION} to Hex.pm"
  EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs mix hex.publish
else
  cat <<EOF

Release artifacts for evision v${EVISION_VERSION} are ready:
  - checksum.exs and checksum.erl (${EXS_COUNT} precompiled targets)
  - lib/generated/ (${CUDA_GEN_COUNT} CUDA binding files + contrib + core)
  - doc/ (${CUDA_DOC_COUNT} Evision.CUDA.* doc pages)

When you are ready to publish to Hex.pm, run:
  EVISION_FETCH_PRECOMPILED=true MIX_ENV=docs mix hex.publish
EOF
fi
