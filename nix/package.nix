# `bin/mparkour` serves the site (see site.nix) on localhost. With dev, it
# serves the maps from web/maps in the directory it runs in, and the game
# reloads its map when it changes (nix/serve.hs).
{
  runCommand,
  makeWrapper,
  writers,
  wasmHaskellPackages,
  site,
  dev ? false,
}: let
  serve =
    writers.writeHaskellBin "serve" {
      # The native GHC the game's package set builds with; the default is
      # haskellPackages', which would mean downloading another GHC.
      inherit (wasmHaskellPackages.buildHaskellPackages) ghc;
      libraries = p: [p.http-types p.relude p.text p.wai p.wai-app-static p.warp];
    }
    ./serve.hs;
in
  runCommand "mparkour" {
    nativeBuildInputs = [makeWrapper];
    meta.mainProgram = "mparkour";
  } ''
    makeWrapper ${serve}/bin/serve $out/bin/mparkour --add-flags "${
      if dev
      then "--dev web/maps "
      else ""
    }${site}"
  ''
