#!/usr/bin/env bash
# First compiler release script.
#
# Usage:
#   ./scripts/release.sh <version>        # e.g. ./scripts/release.sh 0.3.0
#
# What it does (in order):
#   1. Bump version in CMakeLists.txt, fir.json, homebrew formula, src/main.cpp
#   2. Build macOS package (cpack on current build/)
#   3. Patch Homebrew formula url + sha256 for new release
#   4. Build Linux x86_64 packages via Docker
#   5. Run Linux install verification on Ubuntu 22.04 (Docker)
#   6. Run Linux install verification on Debian 12 (Docker)
#   7. Commit version bump + push + tag
#   8. Create GitHub release with all packages
#   9. macOS install verification (brew install stable) + push Homebrew tap

set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$PROJECT"

# ── Args ─────────────────────────────────────────────────────────────────────
if [[ $# -lt 1 ]]; then
    echo "Usage: $0 <version>  (e.g. $0 0.3.0)"
    exit 1
fi
VERSION="$1"

pass() { echo "  ✓ $1"; }
fail() { echo "  ✗ $1"; exit 1; }
step() { echo ""; echo "══════════════════════════════════════════════"; echo "  $1"; echo "══════════════════════════════════════════════"; }

# ── 1. Version bump ──────────────────────────────────────────────────────────
step "1/9  Bumping version to $VERSION"

OLD_VERSION="$(grep -m1 'project(FirstCompiler VERSION' CMakeLists.txt | grep -oE '[0-9]+\.[0-9]+\.[0-9]+')"
if [[ "$OLD_VERSION" == "$VERSION" ]]; then
    echo "  Already at $VERSION — skipping bump"
else
    sed -i.bak "s/project(FirstCompiler VERSION ${OLD_VERSION}/project(FirstCompiler VERSION ${VERSION}/" CMakeLists.txt && rm CMakeLists.txt.bak
    sed -i.bak "s/\"version\": \"${OLD_VERSION}\"/\"version\": \"${VERSION}\"/" fir.json && rm fir.json.bak
    sed -i.bak "s/version \"${OLD_VERSION}\"/version \"${VERSION}\"/" homebrew/first-compiler.rb && rm homebrew/first-compiler.rb.bak
    sed -i.bak "s/firstc version ${OLD_VERSION}/firstc version ${VERSION}/" src/main.cpp && rm src/main.cpp.bak
    sed -i.bak "s/FIRST_VERSION:-[0-9.]*}/FIRST_VERSION:-${VERSION}}/" scripts/install-linux.sh && rm scripts/install-linux.sh.bak
    pass "Bumped $OLD_VERSION → $VERSION"
fi

# ── 2. macOS package ─────────────────────────────────────────────────────────
step "2/9  Building macOS package"
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTS=ON -DBUILD_EXAMPLES=OFF \
    > /tmp/first-cmake.log 2>&1 || fail "cmake configure failed — see /tmp/first-cmake.log"
cmake --build build --parallel > /tmp/first-build.log 2>&1 || fail "cmake build failed"
cd build && cpack > /tmp/first-cpack-mac.log 2>&1 || fail "cpack failed"
cd "$PROJECT"
MAC_TGZ="$(ls dist/first-compiler-${VERSION}-Darwin-*.tar.gz 2>/dev/null | head -1)"
MAC_ZIP="$(ls dist/first-compiler-${VERSION}-Darwin-*.zip 2>/dev/null | head -1)"
MAC_PKG="$(ls dist/first-compiler-${VERSION}-Darwin-*.pkg 2>/dev/null | head -1)"
[[ -f "$MAC_TGZ" ]] && pass "macOS tar.gz: $MAC_TGZ" || fail "macOS tar.gz not found"

# ── 3. Patch Homebrew formula ─────────────────────────────────────────────────
step "3/9  Patching Homebrew formula url + sha256"
# Compute sha256 of the macOS tarball we just built
MAC_SHA256="$(shasum -a 256 "$MAC_TGZ" | awk '{print $1}')"
sed -i.bak \
  -e "s|releases/download/v[0-9.]*/first-compiler-[0-9.]*-Darwin-arm64.tar.gz|releases/download/v${VERSION}/first-compiler-${VERSION}-Darwin-arm64.tar.gz|g" \
  -e "s/sha256 \"[a-f0-9]\{64\}\"/sha256 \"${MAC_SHA256}\"/" \
  homebrew/first-compiler.rb && rm homebrew/first-compiler.rb.bak
pass "Formula url → v${VERSION}, sha256 → ${MAC_SHA256:0:16}…"

# ── 4. Linux x86_64 packages ─────────────────────────────────────────────────
step "4/9  Building Linux x86_64 packages (Docker)"
./scripts/package-linux.sh --arch x86_64 > /tmp/first-linux-build.log 2>&1 \
    || fail "Linux Docker build failed — see /tmp/first-linux-build.log"
LINUX_DEB="dist/first-compiler-${VERSION}-Linux-x86_64.deb"
LINUX_TGZ="dist/first-compiler-${VERSION}-Linux-x86_64.tar.gz"
LINUX_ZIP="dist/first-compiler-${VERSION}-Linux-x86_64.zip"
[[ -f "$LINUX_DEB" ]] && pass "Linux deb: $LINUX_DEB" || fail "Linux deb not found"

# Stage deb for Docker tests
cp "$LINUX_DEB" docker/first-compiler-${VERSION}-Linux-x86_64.deb

# ── 5. Ubuntu 22.04 verification ─────────────────────────────────────────────
step "5/9  Linux verification: Ubuntu 22.04"
docker run --rm --platform linux/amd64 \
  -v "$(pwd)/docker/first-compiler-${VERSION}-Linux-x86_64.deb:/tmp/first.deb" \
  -v "$(pwd)/docker/test-programs:/test-programs" \
  ubuntu:22.04 bash -c "
    export DEBIAN_FRONTEND=noninteractive
    apt-get update -qq 2>/dev/null
    apt-get install -y -qq software-properties-common 2>/dev/null
    add-apt-repository universe -y 2>/dev/null
    apt-get update -qq 2>/dev/null
    apt install -y /tmp/first.deb 2>/dev/null
    bash /test-programs/run-tests.sh
  " > /tmp/first-ubuntu22-test.log 2>&1 \
    || { cat /tmp/first-ubuntu22-test.log; fail "Ubuntu 22.04 verification failed"; }
grep "Results:" /tmp/first-ubuntu22-test.log
pass "Ubuntu 22.04 passed"

# ── 6. Debian 12 verification ─────────────────────────────────────────────────
step "6/9  Linux verification: Debian 12"
docker run --rm --platform linux/amd64 \
  -v "$(pwd)/docker/first-compiler-${VERSION}-Linux-x86_64.deb:/tmp/first.deb" \
  -v "$(pwd)/docker/test-programs:/test-programs" \
  debian:12 bash -c "
    export DEBIAN_FRONTEND=noninteractive
    apt-get update -qq 2>/dev/null
    apt install -y /tmp/first.deb 2>/dev/null
    bash /test-programs/run-tests.sh
  " > /tmp/first-debian12-test.log 2>&1 \
    || { cat /tmp/first-debian12-test.log; fail "Debian 12 verification failed"; }
grep "Results:" /tmp/first-debian12-test.log
pass "Debian 12 passed"

# Clean up staged deb
rm -f "docker/first-compiler-${VERSION}-Linux-x86_64.deb"

# ── 7. Commit + tag + push ───────────────────────────────────────────────────
step "7/9  Committing, tagging, pushing"
git add CMakeLists.txt fir.json homebrew/first-compiler.rb src/main.cpp scripts/install-linux.sh 2>/dev/null || true
git diff --cached --quiet && echo "  (no version changes to commit)" || \
    git commit -m "Bump version to ${VERSION}"
git tag "v${VERSION}" 2>/dev/null || echo "  Tag v${VERSION} already exists — skipping"
git push origin main
git push origin "v${VERSION}"
pass "Pushed main + tag v${VERSION}"

# ── 8. GitHub release ────────────────────────────────────────────────────────
step "8/9  Creating GitHub release v${VERSION}"
NOTES_FILE="$(mktemp)"
# Pull release notes from CHANGELOG.md if present
if grep -q "## \[${VERSION}\]" CHANGELOG.md 2>/dev/null; then
    _start=$(grep -n "## \[${VERSION}\]" CHANGELOG.md | head -1 | cut -d: -f1)
    _next=$(awk -v s="$_start" 'NR>s && /^## \[/{print NR; exit}' CHANGELOG.md)
    if [[ -n "$_next" ]]; then
        sed -n "${_start},$((${_next}-1))p" CHANGELOG.md > "$NOTES_FILE"
    else
        sed -n "${_start},\$p" CHANGELOG.md > "$NOTES_FILE"
    fi
else
    echo "Release ${VERSION}" > "$NOTES_FILE"
fi

gh release create "v${VERSION}" \
  --title "First ${VERSION}" \
  --notes-file "$NOTES_FILE" \
  "$MAC_TGZ" "$MAC_ZIP" "$MAC_PKG" \
  "$LINUX_TGZ" "$LINUX_ZIP" "$LINUX_DEB" \
  2>/dev/null || \
gh release upload "v${VERSION}" \
  "$MAC_TGZ" "$MAC_ZIP" "$MAC_PKG" \
  "$LINUX_TGZ" "$LINUX_ZIP" "$LINUX_DEB" \
  --clobber

rm -f "$NOTES_FILE"
pass "Release published: https://github.com/akkeshavan/first/releases/tag/v${VERSION}"

# ── 9. macOS install verification + push Homebrew tap ────────────────────────
step "9/9  macOS install verification + pushing Homebrew tap"
# Now the GitHub release exists — brew install can download the tarball
cp homebrew/first-compiler.rb \
  "$(brew --repo akkeshavan/first)/Formula/first-compiler.rb" 2>/dev/null || true
brew uninstall --force first-compiler 2>/dev/null || true
brew install akkeshavan/first/first-compiler > /tmp/first-brew.log 2>&1 \
    || { cat /tmp/first-brew.log; fail "brew install failed"; }
bash docker/test-programs/run-tests.sh || fail "macOS verification failed"
pass "macOS install verified"

# Push updated formula to the tap repo on GitHub
TAP_REPO="${HOME}/homebrew-first"
if [[ ! -d "$TAP_REPO/.git" ]]; then
    fail "Homebrew tap repo not found at $TAP_REPO — clone it first:
  git clone git@github.com:akkeshavan/homebrew-first.git ~/homebrew-first"
fi
cp homebrew/first-compiler.rb "$TAP_REPO/first-compiler.rb"
cd "$TAP_REPO"
git add first-compiler.rb
if git diff --cached --quiet; then
    echo "  (formula already up to date)"
else
    git commit -m "Release v${VERSION}: update url and sha256 for pre-built binary"
    git push origin main
    pass "Pushed formula to akkeshavan/homebrew-first"
fi
cd "$PROJECT"

echo ""
echo "══════════════════════════════════════════════"
echo "  Release v${VERSION} complete."
echo "══════════════════════════════════════════════"
