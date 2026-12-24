# The environment for a script that uses Playwright: the library, and the
# Chromium of the same version.
pkgs: {
  NODE_PATH = "${pkgs.playwright-test}/lib/node_modules";
  PLAYWRIGHT_BROWSERS_PATH = pkgs.playwright-driver.browsers-chromium;
  PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS = "true";
}
