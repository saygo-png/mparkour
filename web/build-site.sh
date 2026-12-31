#!/usr/bin/env bash
# Puts the site together in OUT: index.html, the game's wasm with its JS half,
# the maps, and the JS libraries the page loads. Used by nix/site.nix and by CI
# (.github/workflows/deploy.yaml). web/link-preview.mjs then adds link-preview.jpg.
#
# Usage: web/build-site.sh GAME.wasm OUT
# Needs wasm32-wasi-ghc, wasm-opt and esbuild on PATH, THREE, TRYSTERO and
# BROWSER_WASI_SHIM set to those npm packages, and ICONS to the favicons of
# nix/icons.nix (the `wasm` dev shell sets them).
set -euo pipefail
wasm=$1
out=$2

mkdir -p "$out/vendor/three/addons/loaders" "$out/vendor/three/addons/utils" "$out/vendor/browser_wasi_shim"
cp "$(dirname "$0")/index.html" "$out/index.html"
cp "$ICONS"/* "$out"
# Sounds and the font (credited in README.md).
# Writable, also from the read-only Nix store: list.json is added to it.
cp -r --no-preserve=mode "$(dirname "$0")/sounds" "$out/sounds"
cp -r "$(dirname "$0")/fonts" "$out/fonts"
# Models made in Blender, like the wand (web/models/README.md).
mkdir -p "$out/models"
cp "$(dirname "$0")"/models/*.glb "$out/models" || true
# The courses (TrenchBroom maps, editor/README.md).
mkdir -p "$out/maps"
cp "$(dirname "$0")"/maps/*.map "$out/maps"
# Lists what there is for the game.
for folder in sounds maps; do
  files=$(cd "$out/$folder" && printf ',"%s"' *)
  echo "[${files:1}]" >"$out/$folder/list.json"
done
# The page fetches the maps along with the game, so that they are there as soon as it is.
for file in "$out"/maps/*; do
  sed -i "s|^  </head>|    <link rel=\"preload\" href=\"maps/${file##*/}\" as=\"fetch\" crossorigin />\n&|" "$out/index.html"
done
# Makes the game about 40% smaller (20% when compressed), and up to 10% faster.
wasm-opt -O3 --enable-bulk-memory --enable-reference-types --enable-simd --enable-sign-ext \
  --enable-nontrapping-float-to-int --enable-mutable-globals --enable-multivalue --enable-extended-const \
  "$wasm" -o "$out/mparkour.wasm"
# Players in a room compare it.
sed -i "s/GAME_VERSION/$(sha256sum <"$out/mparkour.wasm" | head -c 16)/g" "$out/index.html"
# Generates the JS half of the `foreign import javascript`s (miso's and the game's).
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$out/mparkour.wasm" -o "$out/ghc_wasm_jsffi.js"
# GHC's code makes a lot of garbage, and the browser's pauses to collect it drop
# frames at 144 Hz. These replacements do the same without the garbage. If GHC's
# code changes, the build fails, so that none can silently go missing.
jsffi=$(<"$out/ghc_wasm_jsffi.js")
replace() {
  if ! grep -qF -- "$1" <<<"$jsffi"; then
    echo "ghc_wasm_jsffi.js: expected: $1" >&2
    exit 1
  fi
  jsffi=${jsffi//"$1"/"$2"}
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
cp "$TRYSTERO" "$out/vendor/trystero.js"
chmod -R u+w "$out"
