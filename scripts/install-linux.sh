#!/usr/bin/env bash
# Install the First compiler on Linux from a pre-built release tarball.
# Downloads the correct tarball for the current architecture from GitHub Releases,
# installs to /usr/local (requires sudo) or ~/.local (user-only, no sudo needed).
#
# One-liner:
#   curl -sSfL https://raw.githubusercontent.com/akkeshavan/first/main/scripts/install-linux.sh | bash
#
# Or download and run:
#   curl -LO https://raw.githubusercontent.com/akkeshavan/first/main/scripts/install-linux.sh
#   chmod +x install-linux.sh
#   ./install-linux.sh

set -e

REPO="akkeshavan/first"
VERSION="${FIRST_VERSION:-0.5.7}"
BASE_URL="https://github.com/${REPO}/releases/download/v${VERSION}"

# Detect architecture
ARCH="$(uname -m)"
case "$ARCH" in
    x86_64) ARCH_TAG="x86_64" ;;
    aarch64|arm64)
        echo "Linux arm64/aarch64 is not yet supported."
        echo "Build from source: https://github.com/${REPO}#linux"
        exit 1
        ;;
    *)
        echo "Unsupported architecture: $ARCH"
        echo "Build from source: https://github.com/${REPO}#linux"
        exit 1
        ;;
esac

TARBALL="first-compiler-${VERSION}-Linux-${ARCH_TAG}.tar.gz"
URL="${BASE_URL}/${TARBALL}"

# Choose install prefix
if [[ $EUID -eq 0 ]]; then
    PREFIX="/usr/local"
elif command -v sudo &>/dev/null && sudo -n true 2>/dev/null; then
    PREFIX="/usr/local"
    SUDO="sudo"
else
    PREFIX="${HOME}/.local"
    SUDO=""
fi
PREFIX="${FIRST_PREFIX:-$PREFIX}"

echo "Installing First ${VERSION} for Linux/${ARCH_TAG}"
echo "  Source:  ${URL}"
echo "  Prefix:  ${PREFIX}"
echo ""

# Download
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "Downloading..."
if command -v curl &>/dev/null; then
    curl -sSfL --progress-bar "${URL}" -o "${TMP}/${TARBALL}"
elif command -v wget &>/dev/null; then
    wget -q --show-progress "${URL}" -O "${TMP}/${TARBALL}"
else
    echo "curl or wget is required. Install one and retry."
    exit 1
fi

echo "Extracting..."
tar -xzf "${TMP}/${TARBALL}" -C "${TMP}"

# The tarball unpacks to a single top-level directory
TOP="$(ls -d "${TMP}"/first-compiler-*/)"

echo "Installing to ${PREFIX}..."
${SUDO} mkdir -p "${PREFIX}/bin" "${PREFIX}/lib" "${PREFIX}/include"
for d in bin lib include; do
    if [[ -d "${TOP}${d}" ]]; then
        ${SUDO} cp -R "${TOP}${d}/." "${PREFIX}/${d}/"
    fi
done

# Verify
if [[ ! -x "${PREFIX}/bin/firstc" ]]; then
    echo "Installation failed: ${PREFIX}/bin/firstc not found."
    exit 1
fi

echo ""
echo "firstc installed to ${PREFIX}/bin/firstc"

# Update PATH in shell profile if needed
BIN="${PREFIX}/bin"
LINE="export PATH=\"${BIN}:\$PATH\""

update_profile() {
    local file="$1"
    if [[ -f "$file" ]] && grep -qF "${BIN}" "$file" 2>/dev/null; then
        return
    fi
    echo "${LINE}" >> "$file"
    echo "  Added PATH entry to ${file}"
}

if [[ ":${PATH}:" != *":${BIN}:"* ]]; then
    echo "Adding ${BIN} to PATH..."
    [[ -f "${HOME}/.bashrc" ]]    && update_profile "${HOME}/.bashrc"
    [[ -f "${HOME}/.bash_profile" ]] && update_profile "${HOME}/.bash_profile"
    [[ -f "${HOME}/.zshrc" ]]     && update_profile "${HOME}/.zshrc"
    [[ -f "${HOME}/.profile" ]]   && update_profile "${HOME}/.profile"
    echo ""
    echo "Restart your shell or run:"
    echo "  ${LINE}"
else
    echo "${BIN} is already in PATH."
fi

echo ""
echo "Installation complete. Verify with:"
echo "  firstc --help"
echo "  fir --help"
