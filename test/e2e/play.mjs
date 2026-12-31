// End-to-end test: the built site in a real browser. It binds a key in the
// controls, clicks Play, then plays the scripted course runs of
// test/CourseRuns.hs with synthetic input on the test map they were recorded on
// (web/maps/test-course.map), one
// section after another. It fails on any page error, if a section doesn't reach
// its next checkpoint, or if the wand doesn't point at a crystal. Its parts run
// at the same time.
//
// Usage: node test/e2e/play.mjs SITE_DIR
// SITE_DIR is what web/build-site.sh made (`nix build`'s site, or CI's
// publish/). Needs Playwright with Chromium (`nix develop .#e2e`).

import { createRequire } from "node:module";
import { createServer } from "node:http";
import { readFile } from "node:fs/promises";
import { networkInterfaces } from "node:os";
import { extname, join, normalize } from "node:path";

// Through require, so NODE_PATH finds a Playwright installed outside the repo.
const { chromium } = createRequire(import.meta.url)("playwright");

const site = process.argv[2];
if (!site) {
  console.error("usage: node test/e2e/play.mjs SITE_DIR");
  process.exit(2);
}

// * The scripted runs

// The runs are read from test/CourseRuns.hs, so the native tests and this one
// share them. Its lines look like
//   at 891.66 0.1405 (-0.2617) [Press Jump, Release GA]
// inside one `( section, [...] )` block per section.
const number = String.raw`\(?(-?[\d.e+-]+)\)?`;
const atLine = new RegExp(String.raw`^\s*[[,]?\s*at ${number} ${number} ${number} \[(.*)\]`);
const sectionLine = /^\s*\(\s*(\d+)\s*$/;

async function courseRuns() {
  const source = await readFile(new URL("../CourseRuns.hs", import.meta.url), "utf8");
  const runs = [];
  for (const line of source.split("\n")) {
    const section = line.match(sectionLine);
    if (section) runs.push({ section: Number(section[1]), events: [] });
    const at = line.match(atLine);
    if (at && runs.length > 0) {
      const [, t, yaw, pitch, kinds] = at;
      for (const kind of kinds.split(",").map((k) => k.trim())) {
        runs.at(-1).events.push({ t: Number(t), yaw: Number(yaw), pitch: Number(pitch), kind });
      }
    }
  }
  if (runs.length === 0 || runs.some((r) => r.events.length === 0)) {
    throw new Error("couldn't read the runs in test/CourseRuns.hs; has its format changed?");
  }
  return runs;
}

// * Serving the site

const types = { ".html": "text/html", ".js": "text/javascript", ".mjs": "text/javascript", ".wasm": "application/wasm", ".wav": "audio/wav", ".mp3": "audio/mpeg", ".map": "text/plain" };

function serve(dir) {
  const server = createServer(async (req, res) => {
    const asked = normalize(decodeURIComponent(new URL(req.url, "http://x").pathname)).replace(/^\/+/, "");
    const path = asked === "" ? "index.html" : asked;
    // The browser asks for it, and a 404 would count as a page error.
    if (path === "favicon.ico") return res.writeHead(204).end();
    try {
      const body = await readFile(join(dir, path));
      res.writeHead(200, { "content-type": types[extname(path)] ?? "application/octet-stream" });
      res.end(body);
    } catch {
      res.writeHead(404).end();
    }
  });
  return new Promise((resolve) => server.listen(0, "127.0.0.1", () => resolve(server)));
}

// * Playing

// The keys of the game's actions (src/Mparkour/Bindings.hs), except that GA is
// on the key the test binds.
const keyCodes = { Forward: "KeyW", Back: "KeyS", StrafeLeft: "KeyA", StrafeRight: "KeyD", Jump: "Space", Crouch: "KeyC", GA: "KeyG" };
// Radians per pixel of mouse movement: the game's default (app/Storage.hs).
const sensitivity = 0.0022;

// Sends one event to the page as the browser would: keys and the mouse
// button as their DOM events. Every event carries a look direction, so the
// mouse first moves to turn the camera there. Runs in the page; returns the
// new look direction.
function dispatch({ e, look, codes, sensitivity }) {
  const send = (event) => window.dispatchEvent(event);
  const wrap = (a) => (a > Math.PI ? a - 2 * Math.PI : a < -Math.PI ? a + 2 * Math.PI : a);
  let [yaw, pitch] = look;
  if (e.yaw !== undefined) {
    // The game turns by -movement * sensitivity, and movement is whole pixels.
    const dx = Math.round(-wrap(e.yaw - yaw) / sensitivity);
    const dy = Math.round(-(e.pitch - pitch) / sensitivity);
    if (dx !== 0 || dy !== 0) {
      yaw = wrap(yaw - dx * sensitivity);
      pitch -= dy * sensitivity;
      send(new MouseEvent("mousemove", { movementX: dx, movementY: dy }));
    }
  }
  if (e.kind === "Look") {
    // Done: the mouse moved.
  } else if (e.kind === "Respawn") {
    send(new KeyboardEvent("keydown", { code: "KeyR" }));
    send(new KeyboardEvent("keyup", { code: "KeyR" }));
  } else {
    const [press, action] = e.kind.split(" ");
    const type = press === "Press" ? "down" : "up";
    if (action === "Beam") send(new MouseEvent("mouse" + type, { button: 0 }));
    else send(new KeyboardEvent("key" + type, { code: codes[action] }));
  }
  return [yaw, pitch];
}

// Binds G to GA in the controls; true if it's there and survives a reload.
async function bindGa(page) {
  const row = page.locator(".row", { hasText: /^GA/ });
  await page.click("button:text-is('Controls')", { timeout: 30_000 });
  await row.locator(".add").click();
  await page.waitForSelector(".capture");
  await page.keyboard.press("KeyG");
  await page.waitForSelector(".capture", { state: "detached" });
  await page.reload();
  await page.click("button:text-is('Controls')", { timeout: 30_000 });
  await row.locator(".key").first().waitFor();
  const keys = await row.locator(".key").allTextContents();
  return keys.join() === "L Shift,G";
}

/* Stops the page's clock, which then only moves when the test moves it. */
async function pauseClock(page) {
  await page.clock.pauseAt(await page.evaluate(() => Date.now() + 10_000));
  await page.clock.runFor(500);
}

/* WebGL draws nothing: in software that would keep all cores busy, which the rest of the test needs.
web/link-preview.mjs has the game draw. Runs in the page. */
function drawNothing() {
  for (const draw of ["drawArrays", "drawElements", "drawArraysInstanced", "drawElementsInstanced"]) WebGL2RenderingContext.prototype[draw] = () => {};
}

const checkpointShown = (page) =>
  page.evaluate(() => Number(/Checkpoint (\d+)/.exec(document.querySelector(".status")?.textContent ?? "")?.[1]));

/* True if the game moves on in every animation frame, seen on its timer: drawn late
and several at a time, frames would still count as 144 fps but look like fewer.
The timer shows hundredths of a second, and a frame has a tick (16 ms) or two. */
async function everyFrameShows(page) {
  const time = () => page.evaluate(() => document.querySelector("#time")?.textContent);
  let before = await time();
  let same = 0;
  for (let i = 0; i < 30; i++) {
    await page.clock.runFor(17);
    const now = await time();
    if (now === before) same++;
    before = now;
  }
  return same <= 3;
}

/* True if the fps stay long enough to read: in over two seconds of uneven frames they
change at most once a second. */
async function fpsReadable(page) {
  const seen = [];
  for (let i = 0; i < 100; i++) {
    await page.clock.runFor(i % 3 ? 17 : 34);
    seen.push(await page.evaluate(() => document.querySelector("#fps")?.textContent));
  }
  return parseInt(seen.at(-1)) > 0 && seen.filter((fps, i) => i > 0 && fps !== seen[i - 1]).length <= 3;
}

/* True if a ray out of the wand's tip, the way the end of the wand points, hits the
targeted crystal. three.js calls updateMatrixWorld on what it draws, which gets the
test the scene. */
async function tipHitsCrystal(page) {
  await page.evaluate(async () => {
    const { Object3D } = await import("three");
    const original = Object3D.prototype.updateMatrixWorld;
    Object3D.prototype.updateMatrixWorld = function (...args) {
      if (this.isScene) window.drawnScene = this;
      return original.apply(this, args);
    };
  });
  await page.clock.runFor(500);
  return page.evaluate(async () => {
    const { Raycaster, Vector3 } = await import("three");
    const scene = window.drawnScene;
    const marker = scene.getObjectByName("Tip");
    const tip = marker.getWorldPosition(new Vector3());
    const reach = tip.distanceTo(marker.parent.getWorldPosition(new Vector3())) / 5;
    const end = [];
    marker.parent.traverse((o) => {
      const positions = o.geometry?.attributes.position;
      for (let i = 0; i < (positions?.count ?? 0); i++) {
        const p = new Vector3().fromBufferAttribute(positions, i).applyMatrix4(o.matrixWorld);
        if (p.distanceTo(tip) < reach) end.push(p);
      }
    });
    const middle = end.reduce((a, b) => a.add(b), new Vector3()).divideScalar(end.length);
    // The targeted crystal is where a glow is, a sprite.
    const glow = scene.children.find((o) => o.isSprite && o.visible);
    const crystal = [];
    scene.traverse((o) => {
      if (o.isMesh && glow?.position.equals(o.position)) crystal.push(o);
    });
    return new Raycaster(tip, tip.clone().sub(middle).normalize()).intersectObjects(crystal, false).length > 0;
  });
}

/* Plays one section's run on the page's clock, which is paused: time only
moves when the test moves it, one animation frame at a time, so the run
doesn't depend on how fast the browser draws (software WebGL is slow and
uneven, and the game skips time after a long frame). Returns the look
direction it ended on, and whether it reached the next checkpoint. */
async function playSection(page, section, events, look) {
  // The run starts the moment the player is back at its checkpoint (R), with
  // nothing held from the last one.
  const reset = [...Object.keys(keyCodes), "Beam"].map((a) => ({ t: 0, kind: `Release ${a}` }));
  const script = [...reset, { t: 0, kind: "Respawn" }, ...events];
  let now = 0;
  for (const e of script) {
    if (e.t > now) {
      await page.clock.runFor(Math.round(e.t - now));
      now = Math.round(e.t);
    }
    look = await page.evaluate(dispatch, { e, look, codes: keyCodes, sensitivity });
  }
  // Then give it up to 8 s, as the native test does, to get there.
  const there = () => checkpointShown(page).then((shown) => shown >= section + 2);
  for (let t = now; t < 8000 && !(await there()); t += 100) await page.clock.runFor(100);
  // Software WebGL can leave the game behind the clock: let it catch up.
  const reached = await page
    .waitForFunction((next) => Number(/Checkpoint (\d+)/.exec(document.querySelector(".status")?.textContent ?? "")?.[1]) >= next, section + 2, { timeout: 30_000 })
    .then(() => true, () => false);
  return { look, reached };
}

/* Shows the ways of the first section, and lets go of a GA too early to get anywhere; true if the
game says what was off about it. */
async function mistakeTold(page) {
  let look = [0, 0];
  const send = async (e) => (look = await page.evaluate(dispatch, { e, look, codes: keyCodes, sensitivity }));
  const pressT = () => page.evaluate(() => ["keydown", "keyup"].forEach((e) => window.dispatchEvent(new KeyboardEvent(e, { code: "KeyT" }))));
  await pressT();
  await page.clock.runFor(1000);
  await send({ yaw: -0.124, pitch: 0.145, kind: "Press GA" });
  await page.clock.runFor(400);
  await send({ kind: "Release GA" });
  await page.clock.runFor(3000);
  const told = /Last try: \S+/.test(await page.locator(".ways").textContent());
  await pressT();
  return { look, told };
}

/* Waits until the menu is there or gone. The browser stamps pointer lock changes with
the real time, which the page's clock may have to catch up with. */
async function menuShown(page, shown) {
  for (let i = 0; i < 100 && ((await page.locator(".menu:visible").count()) > 0) !== shown; i++) await page.clock.runFor(500);
}

/* Pauses, and goes to the map selection and back; true if it shows the run just
finished. */
async function runRemembered(page) {
  await page.evaluate(() => document.exitPointerLock());
  await menuShown(page, true);
  await page.click("button:text-is('Maps'):visible");
  await page.clock.runFor(100);
  await page.locator(".map", { hasText: "Tutorial" }).locator(".info").click();
  await page.clock.runFor(100);
  const shown = await page.locator(".details").textContent();
  const [saved, ghost] = await page.evaluate(() => ["runs", "best-run"].map((k) => localStorage[`mparkour.${k}.test-course.map`]));
  return ghost && /date = "\d{4}-\d\d-\d\d \d\d:\d\d"/.test(saved) && /^Tutorial.*✓.*Best time \d+:[\d.]+$/.test(shown);
}

/* Waits until a map is made, which leaves the mouse free, and starts it with a click. Returns whether that is so.
Infinite mode starts by itself if its course is there already. */
async function startMade(page, wait) {
  const locked = () => page.evaluate(() => document.pointerLockElement !== null);
  const making = async () => (await page.locator(".loading, .invitation").count()) > 0;
  for (let i = 0; i < 200 && !(await making()) && !(await locked()); i++) await wait(100);
  if (!(await making())) return locked();
  for (let i = 0; i < 600 && (await page.locator(".loading").count()) > 0; i++) await wait(100);
  if (await locked()) return false;
  await page.click(".invitation");
  await wait(500);
  return true;
}

/* Has the game make a procedural map. */
async function makeMap(page, checkpoints, wait) {
  await page.click("button:text-is('Procedural')");
  await wait(100);
  await page.locator(".row", { hasText: /^Checkpoints/ }).locator("input").fill(checkpoints);
  await page.locator("button:text-is('Play'):visible").last().click();
}

/* Makes a procedural map, plays it and walks out of the checkpoint; true if the
mouse is free until a click starts it, the clock only runs from then on, the way to the next checkpoint is there at once, and walking out only
resets the player, on the same map. */
async function proceduralMap(page) {
  await makeMap(page, "4", (ms) => page.clock.runFor(ms));
  for (let i = 0; i < 100 && (await page.locator(".loading").count()) === 0; i++) await page.clock.runFor(20);
  if (!/Making the map: \d \/ 4/.test(await page.locator(".loading").textContent())) return false;
  if (!(await startMade(page, (ms) => page.clock.runFor(ms)))) return false;
  const status = () => page.locator(".status").textContent();
  if (!/Checkpoint 1 \/ 4.*0:00\..*Deaths 0/.test(await status())) return false;
  const pressT = () => page.evaluate(() => ["keydown", "keyup"].forEach((e) => window.dispatchEvent(new KeyboardEvent(e, { code: "KeyT" }))));
  await pressT();
  await page.clock.runFor(100);
  if (!/launch after/.test(await page.locator(".ways").textContent())) return false;
  await pressT();
  await page.evaluate(() => window.dispatchEvent(new KeyboardEvent("keydown", { code: "KeyW" })));
  await page.clock.runFor(1500);
  await page.evaluate(() => window.dispatchEvent(new KeyboardEvent("keyup", { code: "KeyW" })));
  return /Checkpoint 1 \/ 4.*Deaths [1-9]/.test(await status());
}

/* Starts infinite mode from the menu and walks out of the checkpoint; true if that
ends the run and starts another. The page's clock runs: the game makes the rest of the
course for so many ms of each frame, which don't pass on a paused one. */
async function infiniteRun(page) {
  await page.click("button:text-is('Procedural')");
  await page.locator(".row", { hasText: "Infinite mode" }).locator("button").click();
  if (!(await startMade(page, (ms) => page.waitForTimeout(ms)))) return false;
  const hint = page.locator(".hint");
  if ((await page.locator(".score").textContent()) !== "0" || /You reached/.test(await hint.textContent())) return false;
  await page.evaluate(() => window.dispatchEvent(new KeyboardEvent("keydown", { code: "KeyW" })));
  return hint.filter({ hasText: "You reached 0 checkpoints" }).waitFor({ timeout: 20_000 }).then(() => true, () => false);
}

/* Opens a link to the tutorial on a PC or a phone; true if a click or a tap starts it,
without the menu. */
async function linkedMap(browser, url, phone) {
  const page = await browser.newPage({ viewport: { width: 480, height: 270 }, hasTouch: phone, isMobile: phone });
  await page.addInitScript(drawNothing);
  await page.goto(`${url}?play=test-course.map`);
  await page.locator(".invitation")[phone ? "tap" : "click"]({ timeout: 30_000 });
  const started = await page
    .waitForFunction(() => !document.querySelector(".invitation") && !document.querySelector(".menu").checkVisibility() && /[1-9]/.test(document.querySelector("#time").textContent), null, { timeout: 10_000 })
    .then(() => true, () => false);
  await page.close();
  return started;
}

/* Plays with others in a room, with a relay in here in place of the public ones. Gives what to check. */
async function* rooms(browser, url) {
  const [asked, seen] = [[], []];
  const relay = (socket) =>
    socket.onMessage((message) => {
      seen.push(message);
      const [type, first, ...filters] = JSON.parse(message);
      if (type === "REQ") asked.push({ socket, id: first, topics: filters.flatMap((f) => f["#x"]) });
      if (type === "EVENT") for (const a of asked) if (first.tags.some((t) => a.topics.includes(t[1]))) a.socket.send(JSON.stringify(["EVENT", a.id, first]));
    });
  const visit = async (address, name, version) => {
    const context = await browser.newContext({ viewport: { width: 320, height: 180 } });
    await context.routeWebSocket(/^wss:/, relay);
    // The browsers here connect directly, without the service's servers.
    await context.route(/metered\.live/, (route) => route.fulfill({ json: [] }));
    const page = await context.newPage();
    await page.addInitScript(drawNothing);
    if (version) await page.route(url, async (route) => route.fulfill({ body: (await (await route.fetch()).text()).replace(/(theirs === |send\()"\w+"/g, `$1"${version}"`), contentType: "text/html" }));
    await page.goto(address);
    await page.click("button:text-is('Multiplayer')", { timeout: 30_000 });
    await page.locator("input[type=text]").fill(name);
    await page.locator("input[type=text]").blur();
    return page;
  };
  const shows = (page, text) => page.waitForFunction((t) => document.querySelector(".status")?.textContent.includes(t), text, { timeout: 20_000 }).then(() => true, () => false);

  const anna = await visit(url, "Anna");
  await anna.click("button:text-is('Make a room')");
  await anna.waitForURL(/#room=/);
  await anna.click("button:text-is('Copy the link')");
  await anna.locator("button:text-is('Copied')").waitFor();
  const secret = anna.url().split("#room=")[1];
  const [ben, stranger] = await Promise.all([visit(anna.url(), "Ben"), visit(url, "Mallory")]);
  // This one even knows what the room's topic is made of, but not the password.
  await stranger.evaluate(async (room) => {
    const { joinRoom } = await import("./vendor/trystero.js");
    joinRoom({ appId: "saygo-png/mparkour", password: "wrong", identity: "none" }, room).onPeerJoin(() => (window.met = true));
  }, secret);
  yield [(await shows(anna, "Ben: In the menu")) && (await shows(ben, "Anna: In the menu")), "a friend with the link joins a room"];
  const strangerTries = stranger.waitForTimeout(5000);
  await makeMap(anna, "2", (ms) => anna.waitForTimeout(ms));
  await startMade(anna, (ms) => anna.waitForTimeout(ms));
  yield [await shows(ben, "Anna: Procedural map"), "a friend sees that the other one plays"];
  await ben.click("button:text-is('Join')");
  await startMade(ben, (ms) => ben.waitForTimeout(ms));
  yield [(await shows(anna, "Ben: Checkpoint 1")) && (await shows(ben, "Anna: Checkpoint 1")), "joining a friend starts the same procedural map"];
  const warned = (page) => page.getByText("another version").first().waitFor({ state: "attached", timeout: 20_000 }).then(() => true, () => false);
  yield [(await ben.getByText("another version").count()) === 0, "friends with the same version aren't warned"];
  const carl = await visit(anna.url(), "Carl", "older");
  yield [(await warned(carl)) && (await warned(ben)), "players with different versions are told"];
  yield [await shows(carl, "Anna: Procedural map"), "a friend who comes late hears of the run"];
  await strangerTries;
  yield [!(await stranger.evaluate(() => window.met)), "nobody joins a room without the link"];
  yield [seen.length > 0 && !new RegExp(`${secret}|typ (host|srflx)|a=ice`).test(seen.join()), "the relay sees neither the secret nor addresses"];
}

// * The parts of the test, each in a browser of its own. They give what to check: whether it is so, and what.

/* Opens the game, and notes the page's errors. */
async function openGame(browser, url, errors, paused) {
  const page = await browser.newPage({ viewport: { width: 480, height: 270 } });
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => m.type() === "error" && errors.push(m.text()));
  if (paused) await page.clock.install();
  await page.addInitScript(drawNothing);
  await page.goto(url);
  await page.locator(".map").first().waitFor({ timeout: 30_000 });
  return page;
}

async function* course(browser, url, errors) {
  const page = await openGame(browser, url, errors, true);
  yield [true, "the menu opens on the map selection"];
  yield [await bindGa(page), "the controls bind a key and remember it"];
  await page.click("button:text-is('Play')", { timeout: 30_000 });
  const card = page.locator(".map").first();
  yield [/^TutorialEasy/.test(await card.textContent()), "the map selection shows the tutorial first, as easy and not completed"];
  await card.locator(".start").click();
  const started = await page
    .waitForFunction(() => document.pointerLockElement && ![...document.querySelectorAll(".menu")].some((m) => m.checkVisibility()), null, { timeout: 10_000 })
    .then(() => true, () => false);
  yield [started, "picking a map starts the game"];
  if (!started) return;
  await pauseClock(page);
  yield [await everyFrameShows(page), "every frame shows the game moving on"];
  yield [await fpsReadable(page), "the fps show, and stay long enough to read"];
  // The run starts with the first crystal targeted.
  yield [await tipHitsCrystal(page), "the wand's tip points at the targeted crystal"];
  let { look, told } = await mistakeTold(page);
  yield [told, "a failed try at a way says what was off"];
  for (const { section, events } of await courseRuns()) {
    if (errors.length > 0) return;
    const played = await playSection(page, section, events, look);
    look = played.look;
    yield [played.reached, `section ${section} reaches checkpoint ${section + 2} (the game shows ${await checkpointShown(page)})`];
  }
  yield [await page.locator(".hint", { hasText: "Finished in" }).isVisible(), "the course is finished"];
  yield [await runRemembered(page), "the map selection shows the finished run"];
}

/* Pauses, and saves the procedural map being played; true if the file has its four sections. */
async function mapExported(page) {
  await page.evaluate(() => document.exitPointerLock());
  await menuShown(page, true);
  await page.click("button:text-is('Procedural')");
  await page.clock.runFor(100);
  const [file] = await Promise.all([page.waitForEvent("download"), page.click("button:text-is('Export to TrenchBroom')")]);
  const map = await readFile(await file.path(), "utf8");
  return file.suggestedFilename() === "procedural-1.map" && map.match(/"classname" "checkpoint"/g)?.length === 4;
}

async function* procedural(browser, url, errors) {
  const page = await openGame(browser, url, errors, true);
  await pauseClock(page);
  yield [await proceduralMap(page), "a procedural map starts once it is loaded, knows its ways, and a reset keeps it"];
  yield [await mapExported(page), "a procedural map can be saved for TrenchBroom"];
}

async function* infinite(browser, url, errors) {
  const page = await openGame(browser, url, errors, false);
  yield [await infiniteRun(page), "infinite mode starts, and leaving the checkpoint on foot ends the run"];
}

async function* links(browser, url) {
  for (const phone of [false, true]) yield [await linkedMap(browser, url, phone), `a link to a map starts it on a ${phone ? "phone" : "PC"}`];
}

async function* multiplayer(browser, url) {
  // The browsers can't connect to each other in Nix's sandbox.
  const network = Object.values(networkInterfaces()).some((addresses) => addresses.some((a) => !a.internal));
  if (network) yield* rooms(browser, url);
}

async function main() {
  const server = await serve(site);
  const url = `http://127.0.0.1:${server.address().port}/`;
  let failed = false;
  const check = ([ok, what]) => {
    if (ok) console.log(`ok: ${what}`);
    else console.error(`FAIL, not so: ${what}`);
    failed ||= !ok;
  };
  const run = async (part) => {
    // Full Chromium in its new headless mode (Nix has no headless shell), with
    // SwiftShader for WebGL without a GPU.
    const browser = await chromium.launch({ channel: "chromium", args: ["--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader"] });
    const errors = [];
    try {
      for await (const checked of part(browser, url, errors)) check(checked);
    } catch (e) {
      check([false, `${part.name} runs through: ${e.stack}`]);
    } finally {
      await browser.close();
    }
    for (const e of errors) check([false, `${part.name} has no page error: ${e}`]);
  };
  await Promise.all([course, procedural, infinite, links, multiplayer].map(run));
  server.close();
  return failed;
}

process.exit((await main()) ? 1 : 0);
