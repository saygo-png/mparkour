// Turns the site web/build-site.sh put together into one HTML file that runs
// straight from disk (file://), with no server: CI attaches it to pull
// requests so they can be played by downloading and opening it.
//
// The page's module script and the JS it imports are bundled with esbuild and
// inlined. The files the game fetches (its wasm, the sounds, the maps) are embedded as
// base64, and a `fetch` wrapper answers for them.
//
// Usage: node web/single-file.mjs SITE_DIR OUT.html
// Needs esbuild on PATH (the `wasm` dev shell has it).
import { execFileSync } from "node:child_process";
import { mkdtempSync, readFileSync, readdirSync, rmSync, statSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { extname, join, relative } from "node:path";

const [site, out] = process.argv.slice(2);
if (!site || !out) {
  console.error("Usage: node web/single-file.mjs SITE_DIR OUT.html");
  process.exit(2);
}

const html = readFileSync(join(site, "index.html"), "utf8");
const script = /<script type="module">([\s\S]*?)<\/script>/;
const [, entry] = html.match(script) ?? [];
if (entry === undefined) throw new Error("index.html has no module script");

// esbuild resolves the script's imports relative to its own file, so it is
// written into the site.
const tmp = mkdtempSync(join(tmpdir(), "mparkour-single-"));
const entryFile = join(site, ".single-file-entry.js");
writeFileSync(entryFile, entry);
let bundle;
try {
  execFileSync("esbuild", [entryFile, "--bundle", "--format=esm", "--minify", "--log-level=warning", `--outfile=${join(tmp, "bundle.js")}`], { stdio: "inherit" });
  bundle = readFileSync(join(tmp, "bundle.js"), "utf8");
} finally {
  rmSync(entryFile);
  rmSync(tmp, { recursive: true });
}

// Every file the page fetches at run time, by the path it fetches it at.
const types = { ".wasm": "application/wasm", ".wav": "audio/wav", ".mp3": "audio/mpeg", ".ogg": "audio/ogg", ".map": "text/plain" };
const files = {};
const embed = (dir) => {
  for (const name of readdirSync(dir)) {
    const path = join(dir, name);
    if (statSync(path).isDirectory()) embed(path);
    else if (types[extname(name)]) files[relative(site, path)] = { type: types[extname(name)], data: readFileSync(path).toString("base64") };
  }
};
embed(site);

const shim = `
const files = ${JSON.stringify(files)};
const realFetch = globalThis.fetch;
globalThis.fetch = async (input, init) => {
  const file = typeof input === "string" && files[input.replace(/^\\.\\//, "")];
  if (!file) return realFetch(input, init);
  const bytes = Uint8Array.from(atob(file.data), (c) => c.charCodeAt(0));
  return new Response(bytes, { headers: { "Content-Type": file.type } });
};
`;

// "</script" would end the inline script early.
const inline = (js) => js.replaceAll("</script", "<\\/script");
const page = html.replace(script, () => `<script>${inline(shim)}</script>\n    <script type="module">${inline(bundle)}</script>`);
writeFileSync(out, page);
console.log(`${out}: ${(Buffer.byteLength(page) / 1e6).toFixed(1)} MB, embeds ${Object.keys(files).join(", ")}`);
