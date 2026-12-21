#!/usr/bin/env bash
# First compiler release script.
#
# Usage:
#   ./scripts/release.sh <version>        # e.g. ./scripts/release.sh 0.5.4
#
# What it does:
#   1. Bump version in CMakeLists.txt, fir.json, homebrew formula, src/main.cpp
#   2. Commit version bump
#   3. Push main + tag (e.g. v0.5.4) — triggers GitHub Actions CI
#   4. Wait for CI to finish (builds all platforms + uploads release artifacts)
#   5. Download Darwin-arm64 tarball, compute sha256, push Homebrew tap
#
# NOTE: CI cannot push the Homebrew tap (akkeshavan/homebrew-first).
#       Step 5 always runs locally as part of this script.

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

# ── 0. Pre-flight: full local test suite ─────────────────────────────────────
step "0/5  Pre-flight: test-local.sh --no-docker"

echo "  Running full local test suite (no Docker)…"
if ! bash "$SCRIPT_DIR/test-local.sh" --no-docker; then
  echo ""
  echo "  Pre-flight FAILED. Fix the failures above before releasing."
  exit 1
fi
pass "All local tests passed"

# ── 1. Version bump ──────────────────────────────────────────────────────────
step "1/6  Bumping version to $VERSION"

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
step "2/6  Committing version bump"

git add CMakeLists.txt fir.json homebrew/first-compiler.rb src/main.cpp scripts/install-linux.sh 2>/dev/null || true
if git diff --cached --quiet; then
    echo "  (no version changes to commit — already at ${VERSION})"
else
    git commit -m "Bump version to ${VERSION}"
    pass "Committed"
fi

# ── 3. Tag + push ────────────────────────────────────────────────────────────
step "3/6  Tagging v${VERSION} and pushing"

git tag "v${VERSION}"
git push origin main
git push origin "v${VERSION}"
pass "Pushed main + tag v${VERSION}"

echo ""
echo "  GitHub Actions is now building all platforms."
echo "  Waiting for CI… (this takes ~10 minutes)"
echo ""

# ── 4. Wait for CI ────────────────────────────────────────────────────────────
step "4/6  Waiting for CI to finish"

# Give Actions a moment to register the new run from the tag push
sleep 10

# Find the run triggered by the tag
RUN_ID=""
for i in $(seq 1 12); do
    RUN_ID=$(gh run list --repo akkeshavan/first --workflow=release.yml \
               --branch "v${VERSION}" --limit 1 --json databaseId \
               --jq '.[0].databaseId' 2>/dev/null || true)
    [[ -n "$RUN_ID" && "$RUN_ID" != "null" ]] && break
    echo "  (waiting for run to appear… ${i}/12)"
    sleep 15
done

if [[ -z "$RUN_ID" || "$RUN_ID" == "null" ]]; then
    fail "Could not find GitHub Actions run for v${VERSION}. Check https://github.com/akkeshavan/first/actions"
fi

pass "Found run $RUN_ID — watching…"
gh run watch "$RUN_ID" --repo akkeshavan/first --exit-status 2>&1 | sed 's/^/  /'
pass "CI passed"

# ── 5. Push Homebrew ──────────────────────────────────────────────────────────
step "5/6  Updating Homebrew tap (akkeshavan/homebrew-first)"

HB_TMPDIR=$(mktemp -d)
trap 'rm -rf "$HB_TMPDIR"' EXIT

# Download the Darwin-arm64 tarball from the new release to compute sha256
TARBALL="first-compiler-${VERSION}-Darwin-arm64.tar.gz"
echo "  Downloading $TARBALL…"
gh release download "v${VERSION}" --repo akkeshavan/first \
    --pattern "$TARBALL" --dir "$HB_TMPDIR"
SHA256=$(shasum -a 256 "$HB_TMPDIR/$TARBALL" | awk '{print $1}')
pass "sha256: $SHA256"

# Clone the tap, update the formula, push
git clone git@github.com:akkeshavan/homebrew-first.git "$HB_TMPDIR/tap" --depth=1 2>&1 | sed 's/^/  /'

FORMULA="$HB_TMPDIR/tap/first-compiler.rb"
# version line
sed -i.bak "s/version \"[0-9.]*\"/version \"${VERSION}\"/" "$FORMULA"
# both url lines
sed -i.bak "s|releases/download/v[0-9.]*/first-compiler-[0-9.]*-Darwin-arm64\.tar\.gz|releases/download/v${VERSION}/first-compiler-${VERSION}-Darwin-arm64.tar.gz|g" "$FORMULA"
# both sha256 lines
sed -i.bak "s/sha256 \"[0-9a-f]*\"/sha256 \"${SHA256}\"/g" "$FORMULA"
rm -f "${FORMULA}.bak"

cd "$HB_TMPDIR/tap"
git add first-compiler.rb
git commit -m "homebrew: update formula to v${VERSION}"
git push
pass "Pushed Homebrew tap → v${VERSION}"

# ── 6. Post-release sanity ────────────────────────────────────────────────────
step "6/6  Post-release sanity check"

echo "  Running post-release-sanity.sh ${VERSION} --no-docker…"
echo "  (use 'scripts/post-release-sanity.sh ${VERSION}' to also run Docker)"
if bash "$SCRIPT_DIR/post-release-sanity.sh" "${VERSION}" --no-docker; then
  pass "Post-release sanity passed"
else
  echo ""
  echo "  WARNING: post-release sanity detected failures."
  echo "  The release tag v${VERSION} is already pushed — investigate and patch if needed."
fi

echo ""
echo "══════════════════════════════════════════════"
echo "  Release v${VERSION} complete."
echo ""
echo "  Release:  https://github.com/akkeshavan/first/releases/tag/v${VERSION}"
echo "  Homebrew: brew upgrade first-compiler  → installs v${VERSION}"
echo "  Sanity:   scripts/post-release-sanity.sh ${VERSION}  (re-run with Docker)"
echo "══════════════════════════════════════════════"
