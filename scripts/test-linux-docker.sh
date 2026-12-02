#!/usr/bin/env bash
# Test Linux build, install, and binary packages in Docker.
# Usage:
#   ./scripts/test-linux-docker.sh                      # amd64 build from source
#   ./scripts/test-linux-docker.sh --platform linux/arm64
#   ./scripts/test-linux-docker.sh --tarball dist/first-compiler-*.tar.gz
#   ./scripts/test-linux-docker.sh --both               # amd64 + arm64 sequentially

set -e
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
cd "${PROJECT_DIR}"

if ! command -v docker &>/dev/null; then
    echo "Docker is required. Install: https://docs.docker.com/get-docker/"
    exit 1
fi

PLATFORM="linux/amd64"
TARBALL=""
BOTH=false

while [[ $# -gt 0 ]]; do
    case "$1" in
        --platform) PLATFORM="$2"; shift 2 ;;
        --tarball)  TARBALL="$2";  shift 2 ;;
        --both)     BOTH=true; shift ;;
        *) echo "Unknown arg: $1"; exit 1 ;;
    esac
done

run_for_platform() {
    local plat="$1"
    local arch="${plat##*/}"   # amd64 or arm64
    local image="first-linux-test-${arch}"

    echo ""
    echo "╔══════════════════════════════════════════════╗"
    echo "║  Platform: ${plat}"
    echo "╚══════════════════════════════════════════════╝"
    echo ""

    echo "Building Docker image ${image} ..."
    docker build --platform "${plat}" \
        -f docker/Dockerfile.linux-test \
        -t "${image}" . 2>&1 | tail -3

    if [[ -n "${TARBALL}" ]]; then
        run_tarball_test "${plat}" "${image}"
    else
        run_source_test "${plat}" "${image}"
    fi
}

run_tarball_test() {
    local plat="$1"
    local image="$2"
    local tarball_abs
    tarball_abs="$(cd "$(dirname "${TARBALL}")" && pwd)/$(basename "${TARBALL}")"

    echo "=== Testing pre-built tarball: ${tarball_abs} ==="
    docker run --rm --platform "${plat}" \
        -v "${PROJECT_DIR}:/first:ro" \
        -v "${tarball_abs}:/tmp/first.tar.gz:ro" \
        "${image}" bash -c '
set -e
echo "1. Extract tarball..."
mkdir -p /opt/first-install
tar -xzf /tmp/first.tar.gz -C /opt/first-install --strip-components=1

export PATH=/opt/first-install/bin:$PATH

echo "2. Run install verification suite..."
bash /first/docker/test-programs/run-tests.sh

echo ""
echo "=== Tarball install test: PASS ==="
'
}

run_source_test() {
    local plat="$1"
    local image="$2"

    echo "=== Building from source (${plat}) ==="
    docker run --rm --platform "${plat}" \
        -v "${PROJECT_DIR}:/first" \
        "${image}" bash -c '
set -e
cd /first

echo "1. Configure..."
# Use a platform-specific build dir so parallel platform runs don'\''t clash.
BDIR="build-docker-$(uname -m)"
rm -rf "${BDIR}"
mkdir -p "${BDIR}" && cd "${BDIR}"
cmake .. -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX=/usr/local \
    -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
    -DFIRST_USE_GC=OFF -DBUILD_TESTS=ON -DBUILD_RUNTIME_TESTS=OFF -DBUILD_EXAMPLES=OFF

echo ""
echo "2. Build ($(nproc) cores)..."
cmake --build . -j$(nproc)

echo ""
echo "3. Run compiler unit tests..."
ctest --output-on-failure -j$(nproc)

echo ""
echo "4. Install to /usr/local..."
cmake --install .

echo ""
echo "5. Run install verification suite (firstc + fir + FFI + sqlite)..."
bash /first/docker/test-programs/run-tests.sh

echo ""
echo "=== Linux build, install, and verification: PASS ==="
'
}

if $BOTH; then
    run_for_platform "linux/amd64"
    run_for_platform "linux/arm64"
else
    run_for_platform "${PLATFORM}"
fi

echo ""
echo "All Docker tests passed."
