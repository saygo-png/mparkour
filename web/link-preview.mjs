// Draws the picture that social media show with a link to the game: opens the built
// site in headless Chromium, where the game draws it (`preview` in app/Main.hs).
//
// Usage: node web/link-preview.mjs SITE_DIR
// SITE_DIR is what web/build-site.sh made. Needs Playwright with Chromium
// (`nix develop .#e2e`).

import { createRequire } from "node:module";
import { writeFile } from "node:fs/promises";
import { join } from "node:path";

// Through require, so NODE_PATH finds a Playwright installed outside the repo.
const { chromium } = createRequire(import.meta.url)("playwright");

const site = process.argv[2];
const browser = await chromium.launch({ channel: "chromium", args: ["--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader"] });
const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
page.on("pageerror", (error) => console.error(error));
await page.route("http://localhost/**", (route) => route.fulfill({ path: join(site, new URL(route.request().url()).pathname) }));
await page.goto("http://localhost/index.html?preview=ground-run.map");
const url = await page.locator("img").getAttribute("src");
await writeFile(join(site, "link-preview.jpg"), Buffer.from(url.split(",")[1], "base64"));
await browser.close();
