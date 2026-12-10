#!/bin/bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
DELPHI_VERSION="${DELPHI_VERSION:-37.0}"
CONFIG="${CONFIG:-Debug}"

if [ -z "${DAK_EXE:-}" ]; then
  if [ -x "/mnt/f/projects/MaxLogic/DelphiAIKit/bin/DelphiAIKit.exe" ]; then
    DAK_EXE="/mnt/f/projects/MaxLogic/DelphiAIKit/bin/DelphiAIKit.exe"
  elif [ -x "/mnt/d/projects/MaxLogic/DelphiAiKit/bin/DelphiAIKit.exe" ]; then
    DAK_EXE="/mnt/d/projects/MaxLogic/DelphiAiKit/bin/DelphiAIKit.exe"
  else
    echo "DAK_EXE is not set and DelphiAIKit.exe was not found in standard paths"
    exit 1
  fi
fi

PROJ_ARG="${SCRIPT_DIR}/MaxLogic.Linux.Tests.dproj"
if command -v wslpath >/dev/null 2>&1; then
  PROJ_ARG="$(wslpath -w -a "${PROJ_ARG}")"
fi

"$DAK_EXE" build \
  --project "${PROJ_ARG}" \
  --delphi "${DELPHI_VERSION}" \
  --platform Linux64 \
  --config "${CONFIG}" \
  --show-warnings \
  --ai

BIN_PATH="$(find "${SCRIPT_DIR}" -maxdepth 4 -type f -name 'MaxLogic.Linux.Tests' | head -n 1)"

if [ -z "${BIN_PATH}" ]; then
  echo "Linux test binary not found after build"
  exit 1
fi

chmod +x "${BIN_PATH}"
cd "${ROOT_DIR}"
"${BIN_PATH}" "$@"
