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

mkdir -p "$out/vendor/three/addons/loaders" "$out/vendor/three/addons/utils" "$out/vendor/browser_wasi_shim"
cp "$(dirname "$0")/index.html" "$out/index.html"
# Sound files (credited in README.md).
if [ -d "$(dirname "$0")/sounds" ]; then cp -r "$(dirname "$0")/sounds" "$out/sounds"; fi
# Models made in Blender, like the wand (web/models/README.md), and their
# list: the game asks only for the models it lists, as asking for a missing one
# is a 404.
mkdir -p "$out/models"
models=()
for f in "$(dirname "$0")"/models/*.glb; do
  [ -e "$f" ] || continue
  cp "$f" "$out/models/"
  models+=("\"$(basename "$f")\"")
done
(
  IFS=,
  echo "[${models[*]}]"
) >"$out/models/list.json"
# The courses (TrenchBroom maps, editor/README.md).
cp -r "$(dirname "$0")/maps" "$out/maps"
cp "$wasm" "$out/mparkour.wasm"
# Generates the JS half of the `foreign import javascript`s (miso's and the game's).
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$out/mparkour.wasm" -o "$out/ghc_wasm_jsffi.js"
# GHC's code makes a lot of garbage, and the browser's pauses to collect it drop
# frames at 144 Hz. These replacements do the same without the garbage. If GHC's
# code changes, the build fails, so that a fix can't silently disappear.
jsffi=$(<"$out/ghc_wasm_jsffi.js")
replace() {
  local rest=${jsffi#*"$1"}
  if [[ $rest == "$jsffi" || $rest == *"$1"* ]]; then
    echo "ghc_wasm_jsffi.js: expected exactly one: $1" >&2
    exit 1
  fi
  jsffi=${jsffi%%"$1"*}$2$rest
}
# Freeing a JSVal that isn't an object (most are strings and numbers) threw a
# TypeError here, with a stack trace. Only objects can be registered.
unregister='__ghc_wasm_jsffi_finalization_registry.unregister($1);'
replace "{try { $unregister } catch {}}" \
  "{if ((typeof \$1 === 'object' && \$1 !== null) || typeof \$1 === 'function') $unregister}"
# Every string from Haskell made a new TextDecoder; one is enough.
decoder="new TextDecoder('utf-8', {fatal: true})"
replace "($decoder)" "(globalThis.mparkourTextDecoder ??= $decoder)"
printf '%s\n' "$jsffi" >"$out/ghc_wasm_jsffi.js"
cp "$THREE"/build/three.module.js "$THREE"/build/three.core.js "$out/vendor/three"
cp "$THREE"/examples/jsm/loaders/GLTFLoader.js "$out/vendor/three/addons/loaders"
cp "$THREE"/examples/jsm/utils/BufferGeometryUtils.js "$THREE"/examples/jsm/utils/SkeletonUtils.js "$out/vendor/three/addons/utils"
cp "$BROWSER_WASI_SHIM"/dist/*.js "$out/vendor/browser_wasi_shim"
chmod -R u+w "$out"
