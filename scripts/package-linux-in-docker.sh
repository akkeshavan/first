#!/usr/bin/env bash
# Runs inside the Linux Docker container: configure, build, test, cpack.
# Expects /project to be the First project root (mounted).
set -e

# git is needed by CMake FetchContent (nlohmann_json); install if missing.
if ! command -v git &>/dev/null; then
    apt-get install -y -qq git
fi

cd /project
mkdir -p dist
mkdir -p build-linux
cd build-linux
cmake .. \
    -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_INSTALL_PREFIX=/usr/local \
    -DLLVM_DIR="${LLVM_DIR:-/usr/lib/llvm-15/lib/cmake/llvm}" \
    -DFIRST_USE_GC=OFF \
    -DBUILD_TESTS=ON \
    -DBUILD_EXAMPLES=OFF \
    -DBUILD_RUNTIME_TESTS=OFF
make -j$(nproc)
ctest --output-on-failure
cpack
echo "Linux packages in dist/:"
ls -la ../dist/*.tar.gz ../dist/*.zip ../dist/*.deb 2>/dev/null || true
