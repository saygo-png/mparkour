# The site: web/index.html, the game compiled to wasm, and the JS it loads, put
# together by web/build-site.sh, with the picture for links to it (web/link-preview.mjs). `nix run`
# serves it (package.nix); CI builds the same with cabal for GitHub Pages.
# wasmHaskellPackages must contain mparkour (see flake.nix).
{
  pkgs,
  runCommand,
  nodejs,
  binaryen,
  esbuild,
  wasmHaskellPackages,
  three,
  browser-wasi-shim,
  trystero,
  icons,
}:
runCommand "mparkour-site" ({
    nativeBuildInputs = [wasmHaskellPackages.ghc nodejs binaryen esbuild];
    THREE = three;
    BROWSER_WASI_SHIM = browser-wasi-shim;
    TRYSTERO = trystero;
    ICONS = icons;
  }
  // import ./playwright.nix pkgs) ''
  export HOME=$TMPDIR
  bash ${../web}/build-site.sh ${wasmHaskellPackages.mparkour}/bin/mparkour.wasm $out
  node ${../web}/link-preview.mjs $out
''
