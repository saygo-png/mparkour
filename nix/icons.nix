# The favicons, made from web/logo.svg: the logo itself, much smaller, and PNGs for browsers
# that don't show SVGs and for phones' home screens. The site and the `wasm` dev shell
# use them, so they are only made again when the logo changes.
{
  runCommand,
  writeText,
  svgo,
  resvg,
  oxipng,
}: let
  # The logo's file has a raster image beside the canvas, to draw it from.
  config = writeText "svgo.config.mjs" ''
    export default { multipass: true, plugins: ["preset-default", "removeRasterImages", "removeDimensions"] };
  '';
in
  runCommand "mparkour-icons" {nativeBuildInputs = [svgo resvg oxipng];} ''
    mkdir $out
    svgo --config ${config} ${../web/logo.svg} -o $out/favicon.svg
    resvg -w 48 $out/favicon.svg $out/favicon.png
    resvg -w 180 $out/favicon.svg $out/apple-touch-icon.png
    oxipng -o max --strip all $out/*.png
  ''
