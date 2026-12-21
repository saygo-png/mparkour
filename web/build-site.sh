#!/usr/bin/env bash
# Puts the site together in OUT: index.html, the game's wasm with its JS half,
# and the JS libraries the page loads. Used by nix/site.nix and by CI
# (.github/workflows/deploy.yaml).
#
# Usage: web/build-site.sh GAME.wasm OUT
# Needs wasm32-wasi-ghc on PATH, and THREE and BROWSER_WASI_SHIM set to those
# npm packages (the `wasm` dev shell sets them).
set -euo pipefail
wasm=$1
out=$2

mkdir -p "$out/vendor/three" "$out/vendor/browser_wasi_shim"
cp "$(dirname "$0")/index.html" "$out/index.html"
# Sound files (credited in README.md).
if [ -d "$(dirname "$0")/sounds" ]; then cp -r "$(dirname "$0")/sounds" "$out/sounds"; fi
# The courses (TrenchBroom maps, editor/README.md).
cp -r "$(dirname "$0")/maps" "$out/maps"
cp "$wasm" "$out/mparkour.wasm"
# Generates the JS half of the `foreign import javascript`s (miso's and the game's).
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$out/mparkour.wasm" -o "$out/ghc_wasm_jsffi.js"
cp "$THREE"/build/three.module.js "$THREE"/build/three.core.js "$out/vendor/three"
cp "$BROWSER_WASI_SHIM"/dist/*.js "$out/vendor/browser_wasi_shim"
chmod -R u+w "$out"
