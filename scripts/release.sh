#!/usr/bin/env bash
# First compiler release script.
#
# Usage:
#   ./scripts/release.sh <version>        # e.g. ./scripts/release.sh 0.6.1
#
# Release sequence:
#   0. Pre-flight  — test-local.sh (Mac + Docker Linux, all tests must pass)
#   1. Version bump — CMakeLists.txt, fir.json, homebrew formula, src/main.cpp
#   2. Build Mac   — clean Release build + CPack → dist/first-compiler-X.Y.Z-Darwin-arm64.*
#   3. Commit + tag + push main  → triggers Linux CI only
#   4. GitHub release — create release + upload Darwin-arm64 artifacts
#   5. Homebrew tap — update sha256 from local tarball (no download needed)
#   6. Wait Linux CI — Linux-x86_64 artifact uploads to the same release
#   7. Post-release sanity — download released tarball, run examples + packages

set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$PROJECT"

if [[ $# -lt 1 ]]; then
    echo "Usage: $0 <version>  (e.g. $0 0.6.1)"
    exit 1
fi
VERSION="$1"
REPO="akkeshavan/first"

pass() { echo "  ✓ $1"; }
fail() { echo "  ✗ $1"; exit 1; }
step() {
    echo ""
    echo "══════════════════════════════════════════════════════════════"
    echo "  $1"
    echo "══════════════════════════════════════════════════════════════"
}

# Temp files cleaned up on exit
NOTES_FILE=""
HB_TMPDIR=""
_cleanup() {
    rm -f "$NOTES_FILE"
    rm -rf "$HB_TMPDIR"
}
trap _cleanup EXIT

# ── Validate ──────────────────────────────────────────────────────────────────
if [[ -n "$(git status --porcelain)" ]]; then
    echo "error: working tree is dirty. Commit or stash changes first."
    git status --short
    exit 1
fi

BRANCH="$(git rev-parse --abbrev-ref HEAD)"
if [[ "${BRANCH}" != "main" ]]; then
    echo "error: not on main (on '${BRANCH}'). Release from main."
    exit 1
fi

if git rev-parse "v${VERSION}" &>/dev/null; then
    echo "error: tag 'v${VERSION}' already exists."
    exit 1
fi

command -v gh &>/dev/null || fail "gh CLI not found — install: brew install gh"

# ── 0. Pre-flight: full local test suite ─────────────────────────────────────
step "0/7  Pre-flight — test-local.sh (Mac + Docker Linux)"

echo "  Running all local tests (Mac + Docker Linux, book examples, packages, mathlib)…"
bash "$SCRIPT_DIR/test-local.sh" || {
    echo ""
    echo "  Pre-flight FAILED. Fix all failures before releasing."
    exit 1
}
pass "All local tests passed"

# ── 1. Version bump ──────────────────────────────────────────────────────────
step "1/7  Version bump → $VERSION"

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

# ── 2. Build Darwin-arm64 release package ────────────────────────────────────
step "2/7  Build Darwin-arm64 release package"

BUILD_RELEASE="${PROJECT}/build-release-${VERSION}"
echo "  Build dir: $BUILD_RELEASE"
rm -rf "$BUILD_RELEASE"
mkdir -p "$BUILD_RELEASE"

# Find the LLVM cmake dir via Homebrew (versioned formulae, newest first)
LLVM_DIR=""
for llvm_ver in 22 21 20 19 18 17 16; do
    for pfx in "$(brew --prefix "llvm@${llvm_ver}" 2>/dev/null)" \
               "/opt/homebrew/opt/llvm@${llvm_ver}" \
               "/usr/local/opt/llvm@${llvm_ver}"; do
        candidate="${pfx}/lib/cmake/llvm"
        if [[ -f "${candidate}/LLVMConfig.cmake" ]]; then
            LLVM_DIR="$candidate"
            echo "  LLVM: llvm@${llvm_ver} (${pfx})"
            break 2
        fi
    done
done
if [[ -z "$LLVM_DIR" ]]; then
    for pfx in "$(brew --prefix llvm 2>/dev/null)" \
               "/opt/homebrew/opt/llvm" "/usr/local/opt/llvm"; do
        candidate="${pfx}/lib/cmake/llvm"
        if [[ -f "${candidate}/LLVMConfig.cmake" ]]; then
            LLVM_DIR="$candidate"
            echo "  LLVM: llvm (unversioned)"
            break
        fi
    done
fi
[[ -n "$LLVM_DIR" ]] || fail "LLVM not found via Homebrew. Install: brew install llvm@22"

echo "  Configuring…"
cmake "$PROJECT" \
    -S "$PROJECT" -B "$BUILD_RELEASE" \
    -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_OSX_ARCHITECTURES=arm64 \
    -DCMAKE_OSX_DEPLOYMENT_TARGET=14.0 \
    -DLLVM_DIR="$LLVM_DIR" \
    -DFIRST_USE_GC=OFF \
    -DBUILD_TESTS=OFF \
    -DBUILD_EXAMPLES=OFF \
    -DCMAKE_INSTALL_PREFIX=/usr/local \
    -DCMAKE_PREFIX_PATH="/opt/homebrew" \
    -Wno-dev 2>&1 | tail -3

# Seed ANTLR-generated parser files from the existing dev build so the
# Release build does not regenerate them with a potentially newer (and
# incompatible) antlr4-tools version.
DEV_GEN="${PROJECT}/build/generated"
if [[ -d "$DEV_GEN" && -f "$DEV_GEN/FirstParser.cpp" ]]; then
    mkdir -p "$BUILD_RELEASE/generated"
    cp "$DEV_GEN/"* "$BUILD_RELEASE/generated/"
    echo "  (seeded ANTLR generated files from build/generated)"
fi

echo "  Building…"
cmake --build "$BUILD_RELEASE" --parallel 2>&1 | tail -3

echo "  Packaging (CPack)…"
(cd "$BUILD_RELEASE" && cpack -G "TGZ;ZIP" 2>&1 | grep -v "^CPack: -")

DARWIN_TGZ="${PROJECT}/dist/first-compiler-${VERSION}-Darwin-arm64.tar.gz"
DARWIN_ZIP="${PROJECT}/dist/first-compiler-${VERSION}-Darwin-arm64.zip"
[[ -f "$DARWIN_TGZ" ]] || fail "Darwin tarball not found: $DARWIN_TGZ"
[[ -f "$DARWIN_ZIP" ]] || fail "Darwin zip not found: $DARWIN_ZIP"

SHA256="$(shasum -a 256 "$DARWIN_TGZ" | awk '{print $1}')"
pass "Darwin-arm64 built  sha256=${SHA256:0:12}…  size=$(du -h "$DARWIN_TGZ" | awk '{print $1}')"

# ── 3. Commit + tag + push ───────────────────────────────────────────────────
step "3/7  Commit + tag v${VERSION} + push"

git add CMakeLists.txt fir.json homebrew/first-compiler.rb src/main.cpp scripts/install-linux.sh 2>/dev/null || true
if git diff --cached --quiet; then
    echo "  (no changes — version already at ${VERSION})"
else
    git commit -m "Bump version to ${VERSION}"
    pass "Committed version bump"
fi

git tag "v${VERSION}"
git push origin main
git push origin "v${VERSION}"
pass "Pushed main + tag v${VERSION}  →  Linux CI triggered"

# ── 4. Create GitHub release + upload Darwin artifacts ───────────────────────
step "4/7  Create GitHub release + upload Darwin-arm64"

NOTES_FILE="$(mktemp)"
if grep -q "## \[${VERSION}\]" CHANGELOG.md 2>/dev/null; then
    START=$(grep -n "## \[${VERSION}\]" CHANGELOG.md | head -1 | cut -d: -f1)
    END=$(awk -v s="$START" 'NR>s && /^## \[/{print NR; exit}' CHANGELOG.md || true)
    if [[ -n "$END" ]]; then
        sed -n "${START},$((END-1))p" CHANGELOG.md > "$NOTES_FILE"
    else
        sed -n "${START},\$p" CHANGELOG.md > "$NOTES_FILE"
    fi
else
    echo "First ${VERSION}" > "$NOTES_FILE"
fi

gh release create "v${VERSION}" \
    --repo "$REPO" \
    --title "First ${VERSION}" \
    --notes-file "$NOTES_FILE" \
    "$DARWIN_TGZ" \
    "$DARWIN_ZIP"
pass "Release v${VERSION} created with Darwin-arm64 artifacts"
echo "  https://github.com/${REPO}/releases/tag/v${VERSION}"

# ── 5. Update Homebrew tap ────────────────────────────────────────────────────
step "5/7  Update Homebrew tap (akkeshavan/homebrew-first)"

echo "  sha256: $SHA256  (computed locally — no download needed)"

HB_TMPDIR="$(mktemp -d)"
git clone git@github.com:akkeshavan/homebrew-first.git "$HB_TMPDIR/tap" --depth=1 \
    2>&1 | sed 's/^/  /'

FORMULA="$HB_TMPDIR/tap/first-compiler.rb"
sed -i.bak "s/version \"[0-9.]*\"/version \"${VERSION}\"/" "$FORMULA"
sed -i.bak "s|releases/download/v[0-9.]*/first-compiler-[0-9.]*-Darwin-arm64\.tar\.gz|releases/download/v${VERSION}/first-compiler-${VERSION}-Darwin-arm64.tar.gz|g" "$FORMULA"
sed -i.bak "s/sha256 \"[0-9a-f]*\"/sha256 \"${SHA256}\"/g" "$FORMULA"
rm -f "${FORMULA}.bak"

(cd "$HB_TMPDIR/tap" && \
    git add first-compiler.rb && \
    git commit -m "homebrew: update formula to v${VERSION}" && \
    git push)
pass "Homebrew tap updated → v${VERSION}"

# ── 6. Wait for Linux CI ──────────────────────────────────────────────────────
step "6/7  Wait for Linux CI (GitHub Actions)"

echo "  Linux CI is building (usually 10–15 min)…"
sleep 15

RUN_ID=""
for i in $(seq 1 24); do
    RUN_ID=$(gh run list --repo "$REPO" --workflow=release.yml \
               --branch "v${VERSION}" --limit 1 --json databaseId \
               --jq '.[0].databaseId' 2>/dev/null || true)
    if [[ -n "$RUN_ID" && "$RUN_ID" != "null" ]]; then
        break
    fi
    echo "  (waiting for run to appear… ${i}/24)"
    sleep 15
done
[[ -n "$RUN_ID" && "$RUN_ID" != "null" ]] || \
    fail "Linux CI run not found. Check: https://github.com/${REPO}/actions"

pass "Found CI run $RUN_ID — watching…"
gh run watch "$RUN_ID" --repo "$REPO" --exit-status 2>&1 | sed 's/^/  /'
pass "Linux CI passed — Linux-x86_64 artifact uploaded to release"

# ── 7. Post-release sanity ────────────────────────────────────────────────────
step "7/7  Post-release sanity check"

echo "  Downloading released tarball (Darwin + Linux) and running all checks…"
bash "$SCRIPT_DIR/post-release-sanity.sh" "${VERSION}" && {
    pass "Post-release sanity passed (Mac + Docker Linux)"
} || {
    echo ""
    echo "  WARNING: post-release sanity detected failures."
    echo "  Tag v${VERSION} is already published — investigate and patch as needed."
    echo "  Re-run:  scripts/post-release-sanity.sh ${VERSION}"
}

echo ""
echo "══════════════════════════════════════════════════════════════"
echo "  Release v${VERSION} complete."
echo ""
echo "  Release:  https://github.com/${REPO}/releases/tag/v${VERSION}"
echo "  Homebrew: brew upgrade first-compiler      → installs v${VERSION}"
echo "  Sanity:   scripts/post-release-sanity.sh ${VERSION}  (re-run if needed)"
echo "══════════════════════════════════════════════════════════════"
