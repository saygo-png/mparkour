# The end-to-end test (test/e2e/play.mjs): the built site in headless
# Chromium, from clicking Play through a scripted run of the whole course.
{
  runCommand,
  nodejs_latest,
  playwright-test,
  playwright-driver,
  site,
  tests,
}:
runCommand "mparkour-e2e" {
  nativeBuildInputs = [nodejs_latest];
  # The Playwright library, and the Chromium of the same version.
  NODE_PATH = "${playwright-test}/lib/node_modules";
  PLAYWRIGHT_BROWSERS_PATH = playwright-driver.browsers-chromium;
  PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS = "true";
} ''
  export HOME=$TMPDIR
  node ${tests}/e2e/play.mjs ${site}
  touch $out
''
