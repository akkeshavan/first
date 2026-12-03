#!/usr/bin/env bash
# First compiler release script.
#
# Usage:
#   ./scripts/release.sh <version>        # e.g. ./scripts/release.sh 0.5.4
#
# What it does:
#   1. Bump version in CMakeLists.txt, fir.json, homebrew formula, src/main.cpp
#   2. Commit version bump
#   3. Push main + tag (e.g. v0.5.4)
#
# GitHub Actions (.github/workflows/release.yml) then takes over:
#   - Builds firstc/fir/first-lsp on darwin-arm64, darwin-x86_64,
#     linux-x86_64, linux-arm64
#   - Runs compiler unit tests on each platform
#   - Packages via CPack (tgz, zip, pkg/deb)
#   - Creates GitHub Release with all artifacts
#   - Updates Homebrew formula sha256 and commits to main

set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$PROJECT"

if [[ $# -lt 1 ]]; then
    echo "Usage: $0 <version>  (e.g. $0 0.5.4)"
    exit 1
fi
VERSION="$1"

pass() { echo "  ✓ $1"; }
fail() { echo "  ✗ $1"; exit 1; }
step() { echo ""; echo "══════════════════════════════════════════════"; echo "  $1"; echo "══════════════════════════════════════════════"; }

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

# ── 1. Version bump ──────────────────────────────────────────────────────────
step "1/3  Bumping version to $VERSION"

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

# ── 2. Commit ────────────────────────────────────────────────────────────────
step "2/3  Committing version bump"

git add CMakeLists.txt fir.json homebrew/first-compiler.rb src/main.cpp scripts/install-linux.sh 2>/dev/null || true
if git diff --cached --quiet; then
    echo "  (no version changes to commit — already at ${VERSION})"
else
    git commit -m "Bump version to ${VERSION}"
    pass "Committed"
fi

# ── 3. Tag + push ────────────────────────────────────────────────────────────
step "3/3  Tagging v${VERSION} and pushing"

git tag "v${VERSION}"
git push origin main
git push origin "v${VERSION}"
pass "Pushed main + tag v${VERSION}"

echo ""
echo "══════════════════════════════════════════════"
echo "  GitHub Actions is now building all platforms."
echo ""
echo "  Watch CI:   https://github.com/akkeshavan/first/actions"
echo "  Release:    https://github.com/akkeshavan/first/releases/tag/v${VERSION}"
echo "══════════════════════════════════════════════"
