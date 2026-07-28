# `bin/mparkour` serves the site (see site.nix) on localhost.
{
  runCommand,
  makeWrapper,
  writers,
  wasmHaskellPackages,
  site,
}: let
  serve =
    writers.writeHaskellBin "serve" {
      # The native GHC the game's package set builds with; the default is
      # haskellPackages', which would mean downloading another GHC.
      inherit (wasmHaskellPackages.buildHaskellPackages) ghc;
      libraries = p: [p.wai-app-static p.warp];
    }
    ./serve.hs;
in
  runCommand "mparkour" {
    nativeBuildInputs = [makeWrapper];
    meta.mainProgram = "mparkour";
  } ''
    makeWrapper ${serve}/bin/serve $out/bin/mparkour --add-flags ${site}
  ''
