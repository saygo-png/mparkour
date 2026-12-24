# The site: web/index.html, the game compiled to wasm, and the JS it loads, put
# together by web/build-site.sh. `nix run` serves it (package.nix); CI builds
# the same with cabal for GitHub Pages. wasmHaskellPackages must contain
# mparkour (see flake.nix).
{
  runCommand,
  nodejs,
  binaryen,
  esbuild,
  wasmtime,
  libwebp,
  wasmHaskellPackages,
  three,
  browser-wasi-shim,
}:
runCommand "mparkour-site" {
  nativeBuildInputs = [wasmHaskellPackages.ghc nodejs binaryen esbuild wasmtime libwebp];
  THREE = three;
  BROWSER_WASI_SHIM = browser-wasi-shim;
} ''
  bash ${../web}/build-site.sh ${wasmHaskellPackages.mparkour}/bin/{mparkour,preview}.wasm $out
''
