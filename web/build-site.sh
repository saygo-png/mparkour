#!/usr/bin/env bash
# Puts the site together in OUT: index.html, the game's wasm with its JS half,
# the maps with their previews, and the JS libraries the page loads. Used by nix/site.nix and by CI
# (.github/workflows/deploy.yaml).
#
# Usage: web/build-site.sh GAME.wasm PREVIEW.wasm OUT
# Needs wasm32-wasi-ghc, wasm-opt, esbuild, wasmtime and cwebp on PATH, and THREE
# and BROWSER_WASI_SHIM set to those npm packages (the `wasm` dev shell sets them).
set -euo pipefail
wasm=$1
preview=$2
out=$3

mkdir -p "$out/vendor/three/addons/loaders" "$out/vendor/three/addons/utils" "$out/vendor/browser_wasi_shim"
cp "$(dirname "$0")/index.html" "$out/index.html"
# Sound files (credited in README.md).
cp -r "$(dirname "$0")/sounds" "$out/sounds"
# Models made in Blender, like the wand (web/models/README.md).
mkdir -p "$out/models"
cp "$(dirname "$0")"/models/*.glb "$out/models" || true
# The courses (TrenchBroom maps, editor/README.md), each with a preview for the map
# selection (preview/Main.hs).
mkdir -p "$out/maps"
for map in "$(dirname "$0")"/maps/*.map; do
  cp "$map" "$out/maps/"
  wasmtime run -C cache=n "$preview" <"$map" |
    cwebp -quiet -q 90 -resize 480 270 -o "$out/maps/$(basename "$map" .map).webp" -- -
done
# Lists what is there for the game, as asking for a missing file is a 404.
for folder in models maps; do
  files=$(cd "$out/$folder" && printf ',"%s"' *)
  echo "[${files:1}]" >"$out/$folder/list.json"
done
# Makes the game about 40% smaller (20% when compressed), and up to 10% faster.
wasm-opt -O3 --enable-bulk-memory --enable-reference-types --enable-simd --enable-sign-ext \
  --enable-nontrapping-float-to-int --enable-mutable-globals --enable-multivalue --enable-extended-const \
  "$wasm" -o "$out/mparkour.wasm"
# Generates the JS half of the `foreign import javascript`s (miso's and the game's).
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$out/mparkour.wasm" -o "$out/ghc_wasm_jsffi.js"
# GHC's code makes a lot of garbage, and the browser's pauses to collect it drop
# frames at 144 Hz. These replacements do the same without the garbage. If GHC's
# code changes, the build fails, so that none can silently go missing.
jsffi=$(<"$out/ghc_wasm_jsffi.js")
replace() {
  local rest=${jsffi#*"$1"}
  if [[ $rest == "$jsffi" || $rest == *"$1"* ]]; then
    echo "ghc_wasm_jsffi.js: expected exactly one: $1" >&2
    exit 1
  fi
  jsffi=${jsffi%%"$1"*}$2$rest
}
# Only objects can be registered. Unregistering any other JSVal (most are strings
# and numbers) throws a TypeError, with a stack trace.
unregister='__ghc_wasm_jsffi_finalization_registry.unregister($1);'
replace "{try { $unregister } catch {}}" \
  "{if ((typeof \$1 === 'object' && \$1 !== null) || typeof \$1 === 'function') $unregister}"
# One TextDecoder is enough for all strings from Haskell.
decoder="new TextDecoder('utf-8', {fatal: true})"
replace "($decoder)" "(globalThis.mparkourTextDecoder ??= $decoder)"
printf '%s\n' "$jsffi" >"$out/ghc_wasm_jsffi.js"
esbuild --minify --log-level=warning --outdir="$out/vendor/three" "$THREE"/build/three.module.js "$THREE"/build/three.core.js
cp "$THREE"/examples/jsm/loaders/GLTFLoader.js "$out/vendor/three/addons/loaders"
cp "$THREE"/examples/jsm/utils/BufferGeometryUtils.js "$THREE"/examples/jsm/utils/SkeletonUtils.js "$out/vendor/three/addons/utils"
cp "$BROWSER_WASI_SHIM"/dist/*.js "$out/vendor/browser_wasi_shim"
chmod -R u+w "$out"
