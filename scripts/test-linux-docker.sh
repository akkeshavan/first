#!/usr/bin/env bash
# Test Linux build, install, and optionally a pre-built tarball in Docker.
# Usage:
#   ./scripts/test-linux-docker.sh                   # build from source
#   ./scripts/test-linux-docker.sh --tarball dist/first-compiler-*.tar.gz
#   ./scripts/test-linux-docker.sh --platform linux/arm64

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

while [[ $# -gt 0 ]]; do
    case "$1" in
        --platform) PLATFORM="$2"; shift 2 ;;
        --tarball)  TARBALL="$2";  shift 2 ;;
        *) echo "Unknown arg: $1"; exit 1 ;;
    esac
done

echo "Building Docker image for ${PLATFORM}..."
docker build --platform "${PLATFORM}" \
    -f docker/Dockerfile.linux-test \
    -t first-linux-test .

if [[ -n "${TARBALL}" ]]; then
    # Test that the tarball installs and runs correctly
    TARBALL_ABS="$(cd "$(dirname "${TARBALL}")" && pwd)/$(basename "${TARBALL}")"
    echo ""
    echo "=== Testing pre-built tarball: ${TARBALL_ABS} ==="
    docker run --rm --platform "${PLATFORM}" \
        -v "${PROJECT_DIR}:/first" \
        -v "${TARBALL_ABS}:/tmp/first.tar.gz" \
        first-linux-test bash -c '
set -e
echo "1. Extract tarball..."
mkdir -p /opt/first-install
tar -xzf /tmp/first.tar.gz -C /opt/first-install --strip-components=1

echo ""
echo "2. Verify firstc..."
export PATH=/opt/first-install/bin:$PATH
firstc --help | head -5

echo ""
echo "3. Compile and run hello..."
export FIRST_LIB_PATH=/opt/first-install/lib/first
export LIBRARY_PATH=/opt/first-install/lib
cd /first
firstc examples/chapter-01-hello/src/main.first -o /tmp/hello
/tmp/hello

echo ""
echo "=== Tarball install test: PASS ==="
'
else
    # Build from source inside the container
    echo ""
    echo "=== Testing build from source (${PLATFORM}) ==="
    docker run --rm --platform "${PLATFORM}" \
        -v "${PROJECT_DIR}:/first" \
        first-linux-test bash -c '
set -e
cd /first

# Remove host build dir to avoid CMakeCache path mismatch
rm -rf build

echo "1. Configure..."
mkdir -p build && cd build
cmake .. -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX=/usr/local \
    -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
    -DFIRST_USE_GC=OFF -DBUILD_TESTS=ON -DBUILD_RUNTIME_TESTS=OFF -DBUILD_EXAMPLES=OFF

echo ""
echo "2. Build..."
cmake --build . -j$(nproc)

echo ""
echo "3. Run tests..."
ctest --output-on-failure

echo ""
echo "4. Install..."
cmake --install . --component first

echo ""
echo "5. Verify firstc..."
firstc --help | head -5

echo ""
echo "6. Compile and run hello..."
cd /first
export FIRST_LIB_PATH=/usr/local/lib/first
export LIBRARY_PATH=/usr/local/lib
firstc examples/chapter-01-hello/src/main.first -o /tmp/hello
/tmp/hello

echo ""
echo "=== Linux build and install: PASS ==="
'
fi
