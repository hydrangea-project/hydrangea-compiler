#!/usr/bin/env bash
# Build the Hydrangea VS Code extension and, unless --prepare-only is given,
# install it into the running VS Code server.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
EXT_DIR="${ROOT_DIR}/vscode-hydrangea"
VSIX="${EXT_DIR}/hydrangea-vscode.vsix"

# The highlighter needs the grammar compiled to WebAssembly. The CLI is a native
# binary, so reinstall it if node_modules came from another platform.
cd "${ROOT_DIR}/tree-sitter-hydrangea"
if ! node_modules/.bin/tree-sitter --version >/dev/null 2>&1; then
  npm ci --no-audit --no-fund
fi
npm run build:wasm

cd "${EXT_DIR}"
if [ ! -d node_modules ]; then
  npm ci --no-audit --no-fund
fi
npm run package

if [ "${1:-}" = "--prepare-only" ]; then
  exit 0
fi

# Earlier versions of this script linked the checkout here. Installing over the
# link could write into the checkout, so remove it first.
OLD_LINK="${HOME}/.vscode-server/extensions/hydrangea-project.hydrangea-vscode-0.1.0"
if [ -L "${OLD_LINK}" ]; then
  rm "${OLD_LINK}"
fi

SERVER_CLI="$(find "${HOME}/.vscode-server" -path '*/bin/code-server' -print -quit 2>/dev/null || true)"
if [ -z "${SERVER_CLI}" ]; then
  echo "No VS Code server found. Install ${VSIX} with 'Extensions: Install from VSIX'."
  exit 0
fi
"${SERVER_CLI}" --install-extension "${VSIX}" --force
echo "Hydrangea extension installed. Reload the window if .hyd files are not highlighted."
