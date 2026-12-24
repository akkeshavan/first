#!/usr/bin/env bash
# Build and package the First VSCode extension for macOS arm64 + Linux x64.
#
# Run this whenever:
#   - Language features change (new keywords, syntax)
#   - LSP completions change (new stdlib modules, package support)
#   - New packages are added to first-packages
#   - The extension version bumps
#
# Output: two .vsix files in editors/vscode/
#   first-pl-darwin-arm64-<version>.vsix
#   first-pl-linux-x64-<version>.vsix
#
# To publish both to the Marketplace:
#   export VSCE_PAT=<your-pat>
#   vsce publish --pat $VSCE_PAT \
#     --packagePath first-pl-darwin-arm64-<version>.vsix \
#     --packagePath first-pl-linux-x64-<version>.vsix
#
# Or just push a tag — CI publishes via OIDC automatically.
#
# Requirements: cmake, docker (with first-ci-ubuntu:latest image), node/npm

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VSCODE_DIR="$REPO_ROOT/editors/vscode"
VERSION=$(node -p "require('$VSCODE_DIR/package.json').version")

echo "==> Building VSCode extension v$VERSION"

# ── 1. Install npm deps and compile TypeScript ────────────────────────────────
echo ""
echo "── Installing npm deps and compiling TypeScript ──"
cd "$VSCODE_DIR"
npm ci --silent
npm run compile

# ── 2. Build macOS arm64 first-lsp ───────────────────────────────────────────
echo ""
echo "── macOS arm64: building first-lsp ──"
cmake --build "$REPO_ROOT/build" --target first-lsp --parallel 4
cp "$REPO_ROOT/build/bin/first-lsp" "$VSCODE_DIR/bin/first-lsp-darwin-arm64"
chmod +x "$VSCODE_DIR/bin/first-lsp-darwin-arm64"
# Remove linux binary so it isn't bundled into the mac package
rm -f "$VSCODE_DIR/bin/first-lsp-linux-x64"

# ── 3. Package macOS .vsix ───────────────────────────────────────────────────
echo ""
echo "── Packaging darwin-arm64 .vsix ──"
OUT_MAC="$VSCODE_DIR/first-pl-darwin-arm64-${VERSION}.vsix"
npx @vscode/vsce package --target darwin-arm64 --no-dependencies --out "$OUT_MAC"
echo "   → $OUT_MAC"

# ── 4. Build Linux x64 first-lsp via Docker ──────────────────────────────────
echo ""
echo "── Linux x64: building first-lsp in Docker ──"
docker run --rm --platform linux/amd64 \
  -v "$REPO_ROOT:/src" \
  first-ci-ubuntu:latest \
  bash -c "
    set -e
    cd /src
    rm -rf build-linux
    cmake -B build-linux -G Ninja \
      -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
      -DBUILD_TESTS=OFF -DBUILD_EXAMPLES=OFF \
      -DCMAKE_BUILD_TYPE=Release
    cmake --build build-linux --target first-lsp -j4
  "
cp "$REPO_ROOT/build-linux/bin/first-lsp" "$VSCODE_DIR/bin/first-lsp-linux-x64"
rm -rf "$REPO_ROOT/build-linux"
# Remove mac binary so it isn't bundled into the linux package
rm -f "$VSCODE_DIR/bin/first-lsp-darwin-arm64"

# ── 5. Package Linux .vsix ───────────────────────────────────────────────────
echo ""
echo "── Packaging linux-x64 .vsix ──"
OUT_LINUX="$VSCODE_DIR/first-pl-linux-x64-${VERSION}.vsix"
npx @vscode/vsce package --target linux-x64 --no-dependencies --out "$OUT_LINUX"
echo "   → $OUT_LINUX"

# ── 6. Restore macOS binary ───────────────────────────────────────────────────
cp "$REPO_ROOT/build/bin/first-lsp" "$VSCODE_DIR/bin/first-lsp-darwin-arm64"
rm -f "$VSCODE_DIR/bin/first-lsp-linux-x64"

# ── Done ─────────────────────────────────────────────────────────────────────
echo ""
echo "==> Done. Publish both to Marketplace:"
echo "    vsce publish --pat \$VSCE_PAT \\"
echo "      --packagePath $OUT_MAC \\"
echo "      --packagePath $OUT_LINUX"
echo ""
echo "    Or push a tag — CI publishes via OIDC automatically."
