# `single-file SITE_DIR OUT.html` (web/SingleFile.hs): the site as one HTML file
# that runs from disk. CI attaches it to pull requests.
{
  lib,
  writers,
  runCommand,
  makeWrapper,
  esbuild,
  haskellPackages,
}: let
  program =
    writers.writeHaskellBin "single-file" {
      # The native GHC the game's package set builds with; the default is
      # haskellPackages', which would mean downloading another GHC.
      inherit (haskellPackages) ghc;
      libraries = p: [p.aeson p.base64-bytestring p.relude];
    }
    ../web/SingleFile.hs;
in
  runCommand "single-file" {
    nativeBuildInputs = [makeWrapper];
    meta.mainProgram = "single-file";
  } ''
    makeWrapper ${program}/bin/single-file $out/bin/single-file --prefix PATH : ${lib.makeBinPath [esbuild]}
  ''
