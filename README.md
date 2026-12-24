# mparkour

A first-person parkour game in the browser, built around a winged-healer
movement kit: fly to targets with GA, launch out of it with
slingshots and superjumps, glide, and bunnyhop across flat ground where only
the checkpoint circles are safe to stand on. It is a Haskell [miso](https://github.com/haskell-miso/miso) app
compiled to WebAssembly, drawn with three.js. `AGENTS.md` is the design spec.

```sh
nix run              # build and serve on http://localhost:8000
nix run . -- 8080    # another port
nix run .#optimized  # optimized like the deployed build (slower to build)
nix run .#dev        # in the repository: reloads the map being played when it changes
nix flake check      # the acceptance tests, the end-to-end test, hlint, stan and the proofs
```

Controls (the menu's settings change the keys): mouse to look, `WASD` to move,
hold `Shift` for GA (to the crystal under the crosshair, or the beamed one),
`Space` to jump (in GA: slingshot where you look; held in the air: glide), `C`
to crouch (in GA: superjump), left click to beam the crystal, `R` to go back to
the last checkpoint, `Shift` + `F` + `E` to restart the run, `Esc` to pause. The
browser's fullscreen (`F11`) stays on through pausing. Phones get a joystick and
buttons, and dragging on the right half of the screen looks around. Holding `Shift` with nothing targeted starts
GA as soon as the crystal comes under the crosshair. There is one crystal; it
moves on when you reach a checkpoint or pick up a refresh orb, and the places it
can be show in gray until free mode. Most sections allow one GA;
refresh orbs give it back. Reaching a checkpoint resets GA's cooldown. On levels with unlimited GA, an ∞ shows next to
the GA meter. Reaching the last checkpoint stops the timer and starts free
mode: the ground is safe everywhere, deaths stop counting, every crystal
can be used and GA is unlimited, until you restart the run.

**Maps.** Play opens the map selection: each map's preview, title, difficulty
(the [community's scale](https://mercyparkour.codes/extras)) and whether you have
completed it. Clicking a map plays it. Its Details button opens a sidebar with its description, your best time and
the times of all your completed runs. The browser remembers them.

**Infinite mode.** The menu's other mode is a random course without an end that
gets harder. The score is the number of checkpoints you reach, and one reset ends
the run. Every section is possible with one GA and a slingshot or a superjump: the
game checks that before it adds it.

**Tuning the GA curve.** Pause (`Esc`) and open "GA curve tuning" in the menu:
the sliders change the flight live. When it feels right, copy the values shown
under them into `src/Mparkour/Config.hs` to make them the default.

**Settings.** The menu's settings page has the look sensitivity, the volume, a toggle mode
for GA (on by default on phones), the frame timing display, the noise effects
(smooth shading when off), rain, the colorscheme and the keys. Every action takes any
number of bindings: `+` adds one, clicking one removes it. A binding is a key or a mouse button, or several held
together, like `Shift` + `F` + `E`. The browser remembers them. Reset puts
all of the settings page back to its defaults, `defaultOptions` in `app/Storage.hs`.

**Colorschemes.** `src/Mparkour/Scheme.hs` has the ones that come with the game.
The settings' `+` copies the current one, with a picker for each colour. Reset
keeps your schemes.

## How it works

| Path | What it is |
| --- | --- |
| `src/Mparkour/Sim.hs` | The movement rules as a pure fixed-tick step: input events in, player state out. |
| `src/Mparkour/Config.hs` | Every tunable constant (sim rate, speeds, GA, launches, windows). |
| `src/Mparkour/Geometry.hs` | Convex polyhedra from level records, exact signed distance, capsule contacts, line of sight. |
| `src/Mparkour/Level.hs` | Level records: solids, crystals, checkpoints, orbs. |
| `src/Mparkour/MapFile.hs` | Reads a TrenchBroom `.map` into a level. |
| `src/Mparkour/Infinite.hs` | Infinite mode's courses: random sections that get harder, kept only if they can be done. |
| `src/Mparkour/Reach.hs` | The passability checker: finds a launch that gets through a section. |
| `src/Mparkour/Clearance.hs` | Its collision maths: whether a whole flight misses a block. |
| `web/maps/` | The courses, as TrenchBroom maps, which the map selection shows. The tests play `test-course.map` with the recorded runs in `test/CourseRuns.hs`. |
| `editor/` | TrenchBroom's setup for the game: game config, entity definitions, textures. |
| `src/Mparkour/Bindings.hs` | Which keys do what: any number of bindings per action, each one or more keys held together. |
| `src/Mparkour/Scheme.hs` | The colorschemes, and what each of their colours is for. |
| `src/Mparkour/Math.hs` | The pure maths: 3D vectors, and quaternions for the camera and for the wand and beam that turn toward a crystal. |
| `app/Main.hs` | The miso app: the frame loop, and every effect of a change to the model (sound, storage, bindings). |
| `app/Model.hs` | The game around the sim as pure functions: the run clock, the menu's page, the options, loading a course. |
| `app/View.hs` | The HUD, the menu and the touch buttons. |
| `app/Input.hs` | Browser input as timestamped events: keys, mouse buttons, pointer-lock mouse look. |
| `app/Sound.hs` | Sound effects with WebAudio, from samples and oscillators. |
| `app/Storage.hs` | The options, completed runs and colorschemes in the browser's storage. |
| `app/FrameStats.hs` | The numbers of the frame timing display. |
| `app/Render.hs` | The three.js scene, built from the same polygons the physics uses. |
| `app/Grain.hs` | The noise shading: the colorscheme's colours mixed by simplex noise that sticks to the surfaces. |
| `app/Three.hs` | Types for the parts of three.js the game uses. |
| `app/Web.hs` | Small helpers over miso's JS DSL: objects, method calls, promises, canvas textures. |
| `test/Acceptance.hs` | The acceptance tests of `AGENTS.md` section 8, and replays that clear each course section. |
| `test/proofs/ClearanceProofs.hs` | The Liquid Haskell proof that `Clearance.hs` is right. |
| `test/e2e/play.mjs` | The end-to-end test: the built site in headless Chromium, from Play through the course runs of `test/CourseRuns.hs`. |
| `web/previews.mjs` | Has the game draw the picture of each map that the map selection shows, in headless Chromium, when the site is built. |
| `web/index.html` | Loads three.js and the wasm module, then calls `start` (the game's `main`). |
| `web/models/` | Models made in Blender (glTF binary), like the wand, `wand.glb`. Optional; see its README for how to export one. |

**The sim** (`Mparkour.Sim`) is `tickPlayer :: Level -> [Event] -> PlayerState
-> PlayerState` at a fixed 62.5 Hz, like Overwatch. It reads nothing but its arguments, so a run
is the level, the sim rate and the input log, and replaying the log reproduces
it: the tests do exactly that. An `Event` is a key press or release (or a look
change) with its time in milliseconds and the look direction at that moment, so
a slingshot uses the direction you looked at the instant you pressed jump. Each
tick follows the tick order of `AGENTS.md` section 5: events in order, GA,
desired velocity and gravity, move and collide in sub-steps, the landing jump,
then checkpoints, orbs and kill zones. Techs (slingshot, superjump, crouch GA,
cancel GA slingshot, bunnyhop, propjump, ...) are not coded anywhere; they come
out of those rules, and the tests check that they do.

**The passability checker** (`Mparkour.Reach`) simulates nothing. It cuts a flight
into a few legs that only rise or only fall, so a leg misses a solid if it is above
or below it at both ends of the time that it is within the solid's sides.
[Liquid Haskell](https://ucsd-progsys.github.io/liquidhaskell/) proves that
(for real numbers: rounding is not covered). The tests play the launches it finds in
the sim.

**Exact colliders.** Every solid is a convex polyhedron built from one record
(a brush from the map: the space inside its planes). The physics uses its exact
signed distance; the renderer draws `polyFaces` of the same polyhedron. The crystal is not solid: GA stops short
of it, and it never blocks a line of sight. Checkpoints are flat circles on
the ground, drawn as the circle your feet must land in; orbs are spheres.

**The frame loop** (`app/Main.hs`). The game is miso's context, which can change
without miso drawing anything. Each animation frame is a message with the
input events that arrived (`Input.drain`); it moves the game on with `Model.nextFrame`.
That is a pure function: it maps their browser timestamps onto the run clock,
runs as many sim ticks as the clock has passed, keeps the last two states, and
says which sounds to play. `Render.draw` draws the scene on the `<canvas>`,
interpolated between those states, with the latest mouse look, so turning never
waits for a tick. The page (`app/View.hs`) is made of small components that each pick
what they show from the game, and miso builds one again only when that changes. A redraw makes
miso wait for the next animation frame, so `showLive` writes the GA meter and the
clocks, which change all the time, straight to the page.

**Drawing** (`app/Render.hs`). Everything that moves by itself (dissolves, the
wand's sway, the leaf) is one value, `Motion`. The pure `advance` moves it on to
the frame's time, and `draw` hands the result to three.js.

**JS calls** are all Haskell. three.js objects have the types of `Three` (`Mesh`,
`MeshBasicMaterial`, `Scene`...) and typed properties for the ones the game sets often
(`(Three.opacity .= 0.5) mat`); everything else goes through miso's DSL (`#`
calls a method, `!` reads a property, `setField` writes one) and a few helpers
in `Web` (`object ["opacity" := 0.8]` makes a JS object, `await` waits for a
promise in its own thread). Textures are drawn with miso's
canvas DSL. The maths of where things go (camera, wand, beam) is done in
Haskell with `Mparkour.Math`, and three.js only gets the results. The only
JavaScript is the loader in `web/index.html`.

**Tuning.** Constants marked `[measured]` in `Mparkour/Config.hs` come from
Overwatch Workshop logs of Mercy's movement; the rest are starting values. Change
them there and run the tests; the `course sections clear` tests fail if a change
makes the test map `web/maps/test-course.map` impossible.

## Making courses

Courses are made in [TrenchBroom](https://trenchbroom.github.io/), a level
editor for Quake-style maps, and saved as `.map` files in `web/maps/`. Its
brushes are convex solids, exactly what the physics collides with, so whatever
you build is drawn and collided the same. `editor/README.md` says how to set it
up and how courses are marked up (ground, slippery, kill zones, checkpoints,
crystals, orbs).

Run `nix run .#dev` in the repository and open the game: each time you save the
map in TrenchBroom, the game swaps the new course in where you stand. A map
that doesn't load shows why on screen, and the last good one stays. A new
map in `web/maps/` is in the map selection after `nix run .#dev` starts again.

## Developing

`nix develop` gives you native GHC with the game's dependencies, `cabal`
and HLS. miso compiles natively too (its JS calls just aren't usable there), so
HLS and `cabal build` work on all of the code, and `cabal test` runs the
acceptance tests. For the real thing, `nix run` builds it for wasm; after the
first build only the game is rebuilt.

The shell also has `wasm32-wasi-cabal`, for building the wasm by hand
(`wasm32-wasi-cabal build`).

**The end-to-end test** (`test/e2e/play.mjs`) opens the built site in
headless Chromium, binds a key in the settings, picks the test map, and plays the scripted course runs with
synthetic input, failing on any page error or a section that doesn't reach
its checkpoint. The page's clock is paused and moved one frame at a time, so
slow software WebGL doesn't change the run. `nix flake check` runs it on the
optimized build, and CI runs it on the site it is about to deploy. By hand:
`nix develop .#e2e --command node test/e2e/play.mjs SITE_DIR`, where
`SITE_DIR` is a built site (`publish/` from CI's build, or the `-site`
derivation behind `nix build`).

## The build

- `nix/wasm-haskell.nix` is nixpkgs' Haskell package set, with its
  compiler swapped for the wasm GHC from
  [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta)
  (fetched from its GitHub mirror).
  Dependency versions come from nixpkgs, and each dependency is its own cached
  derivation. The GHC version is `ghcVersion` in `flake.nix`, the one place to
  change it; it picks both the wasm GHC and nixpkgs' native package set.
- `flake.nix` adds miso and `mparkour` to that set with `callCabal2nix`, building the game without
  optimization for `nix run`. `nix run .#optimized` uses a second set where
  every package gets the flags of `cabal.project.release`. It also adds them to
  the native set, for the dev shell.
- `web/build-site.sh` puts the site together from the built `.wasm`: it
  optimizes that with binaryen's `wasm-opt`, minifies three.js with esbuild,
  generates `ghc_wasm_jsffi.js` with GHC's post-linker (the JS half of the
  Haskell↔JS calls) and puts both next to `index.html` and the JS libraries.
  `nix/site.nix` runs it on the Nix-built game, and then `web/previews.mjs`.
- `nix/package.nix` is what `nix run` starts: `nix/serve.hs`, Warp serving the
  site with caching turned off. Everything in the Nix store is dated 1970, so a browser
  that caches the files never notices a new build.
- Every external piece is a flake input: nixpkgs (and with it the Haskell
  dependencies), ghc-wasm-meta, miso, three.js and browser_wasi_shim
  (which gives the wasm module stdout/stderr in the console). `nix flake update`
  updates them; miso and the JS libraries are tarballs pinned by version in
  `flake.nix`.

## Deploying

`.github/workflows/deploy.yaml` builds the game and publishes it on GitHub
Pages on every push to `main`. It needs Pages' source set to "GitHub Actions"
in the repository's settings.

CI doesn't use `nix build`: nixpkgs compiles every Haskell package's
`Setup.hs` with a native GHC, which would be several GB more to download or
cache. Instead it builds with `wasm32-wasi-cabal` in the `wasm` dev shell, which
only has the wasm toolchain (`nix develop .#wasm`), and with
`cabal.project.release`: `-O2`, aggressive specialisation across packages, and
a pinned Hackage `index-state` (bump it to update the dependencies). Then it runs
`web/build-site.sh`.

Two caches keep it quick: the Nix store, which only holds the wasm toolchain
(about 1 GB), and the cabal store with the built dependencies (under 100 MB).
Without them, a build takes a few minutes.

A pull request's run keeps the site it built, and a record that the checks passed,
under a hash of the files they came from. A later run with the same files, like the
one on `main` after a merge, uses those instead of building and testing again
(`.github/find-results.sh`). Starting a workflow by hand always does the work.

To build what CI deploys locally:

```sh
nix develop .#wasm
wasm32-wasi-cabal build --project-file=cabal.project.release exe:mparkour
web/build-site.sh "$(wasm32-wasi-cabal list-bin --project-file=cabal.project.release exe:mparkour)" publish
nix develop .#e2e --command node web/previews.mjs publish
```

## Credits

- [Crow Caw](https://opengameart.org/content/crow-caw) by zeroisnotnull
  (CC0), the orb pickup sound: `web/sounds/crow_caw.wav`.
- [Lun.wav](https://freesound.org/people/HuntersCrossbow/sounds/156058/) by
  HuntersCrossbow ([CC BY-NC 3.0](https://creativecommons.org/licenses/by-nc/3.0/),
  so not for commercial use), the sound of finishing the course:
  `web/sounds/lun.mp3`. Changed: converted to MP3.
- [Symphonic Choir Arpeggio - I - Variation II](https://freesound.org/people/GregorQuendel/sounds/685055/)
  by GregorQuendel ([CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/),
  so not for commercial use), the GA, launch and bhop sounds
  and the hint of a choir in the footsteps:
  `web/sounds/ga.wav`, `web/sounds/launch.wav`, `web/sounds/launch_full.wav`,
  `web/sounds/bhop.wav` and `web/sounds/footsteps.wav`. Changed: the opening is
  evened out into a smooth swell, and short pieces are overlapped into chords, some
  of them an octave or two up or down. The bhop sound is a single note.
- [Wine glass clink deeper.wav](https://freesound.org/people/lmr9/sounds/178178/)
  by lmr9 (CC0), the checkpoint sound: `web/sounds/checkpoint.wav`. Changed: louder,
  and it dies away faster.
- [144BPM_Frigid_Loops_Blacksmith52_choir](https://freesound.org/people/Blacksmith52/sounds/852135/)
  by Blacksmith52 (CC0), the glide sound: `web/sounds/glide.mp3`. Changed: the end
  blends into the start, so that it loops cleanly, and converted to MP3.
- [Surface-Stable Fractal Dithering](https://runevision.com/tech/dither3d/) by
  Rune Skovbo Johansen (runevision), which the game's noise shading
  (`app/Grain.hs`) is modelled on. Its source:
  [runevision/Dither3D](https://github.com/runevision/Dither3D). The game uses the
  idea, not the code: patterns fixed to surfaces that keep their size on the
  screen, here with simplex noise instead of dots.
