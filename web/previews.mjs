// Draws the previews for the map selection: opens the built site in headless
// Chromium, where the game draws a picture of each map (`preview` in app/Main.hs).
//
// The first map's is also the picture that social media show with a link to the game.
//
// Usage: node web/previews.mjs SITE_DIR
// SITE_DIR is what web/build-site.sh made. Needs Playwright with Chromium
// (`nix develop .#e2e`).

import { createRequire } from "node:module";
import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

// Through require, so NODE_PATH finds a Playwright installed outside the repo.
const { chromium } = createRequire(import.meta.url)("playwright");

const site = process.argv[2];
const browser = await chromium.launch({ channel: "chromium", args: ["--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader"] });
const context = await browser.newContext({ viewport: { width: 960, height: 540 } });
await context.route("http://localhost/**", (route) => route.fulfill({ path: join(site, new URL(route.request().url()).pathname) }));
const maps = JSON.parse(await readFile(join(site, "maps/list.json"), "utf8"));
await Promise.all(
  maps.map(async (map) => {
    const page = await context.newPage();
    page.on("pageerror", (error) => console.error(error));
    await page.goto(`http://localhost/index.html?preview=${encodeURIComponent(map)}`);
    const url = await page.locator("img").getAttribute("src");
    await writeFile(join(site, "maps", map.replace(/map$/, "webp")), Buffer.from(url.split(",")[1], "base64"));
    // A JPEG because not every site shows WebP.
    if (map === maps[0]) await page.locator("img").screenshot({ path: join(site, "link-preview.jpg"), quality: 90 });
  }),
);
await browser.close();
