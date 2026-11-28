#!/usr/bin/env bash
# Build Linux release tarballs for x86_64 and arm64 using Docker.
# Output lands in dist/. Requires Docker with multi-platform support.
# Usage: ./scripts/package-linux.sh [--arch x86_64|arm64|both]

set -e
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
cd "${PROJECT_DIR}"

if ! command -v docker &>/dev/null; then
    echo "Docker is required. Install: https://docs.docker.com/get-docker/"
    exit 1
fi

# Parse --arch flag (default: both)
ARCH="${1:-both}"
if [[ "$1" == "--arch" ]]; then ARCH="$2"; fi

mkdir -p dist

build_for_platform() {
    local platform="$1"   # linux/amd64 or linux/arm64
    local arch_tag="$2"   # x86_64 or arm64
    local image="first-linux-build-${arch_tag}"

    echo ""
    echo "=== Building for ${platform} (${arch_tag}) ==="
    docker build --platform "${platform}" \
        -f docker/Dockerfile.linux \
        -t "${image}" .

    docker run --rm --platform "${platform}" \
        -v "${PROJECT_DIR}:/project" \
        "${image}"
}

case "${ARCH}" in
    x86_64|amd64)
        build_for_platform linux/amd64 x86_64
        ;;
    arm64|aarch64)
        build_for_platform linux/arm64 arm64
        ;;
    both|*)
        build_for_platform linux/amd64 x86_64
        build_for_platform linux/arm64 arm64
        ;;
esac

echo ""
echo "=== Done. Linux packages in dist/: ==="
ls -la dist/*.tar.gz dist/*.zip dist/*.deb 2>/dev/null || true
