# The end-to-end test (test/e2e/play.mjs): the built site in headless
# Chromium, from clicking Play through a scripted run of the whole course.
{
  pkgs,
  runCommand,
  nodejs_latest,
  site,
  tests,
}:
runCommand "mparkour-e2e" ({nativeBuildInputs = [nodejs_latest];} // import ./playwright.nix pkgs) ''
  export HOME=$TMPDIR
  node ${tests}/e2e/play.mjs ${site}
  touch $out
''
