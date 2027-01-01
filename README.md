# mparkour

**[Play it](https://saygo-png.github.io/mparkour/)**

A first-person parkour game in the browser, built around a winged-healer movement kit: fly to crystals with GA,
launch out of it with slingshots and superjumps, glide, and bunnyhop between checkpoints. Touching the ground
anywhere else sends you back. Play the maps, random ones, or an infinite course, alone or with friends as ghosts.

It is a Haskell [miso](https://github.com/haskell-miso/miso) app compiled to WebAssembly, drawn with three.js.
`AGENTS.md` is the design spec.

```sh
nix run              # build and serve on http://localhost:8000
nix run . -- 8080    # another port
nix run .#optimized  # optimized like the deployed build (slower to build)
nix run .#dev        # in the repository: reloads the map being played when it changes
nix flake check      # all tests and lints
```

`?play=test-course.map` in the address opens that map instead of the menu.

In a multiplayer room, the browsers connect directly, so everyone in it can find out the others' IP addresses.

## The code

- `src/Mparkour/`: the game's rules, as pure code. `Sim.hs` is the movement: a fixed-tick step from inputs to the
  next player state. Techs like the superjump aren't coded anywhere; they come out of its rules. `Config.hs` has every
  constant, `Procedural.hs` makes the random maps, and `Model.hs` is the game around the sim.
- `app/`: the browser side. `Main.hs` has the frame loop, `View.hs` the menu and HUD, and `Render.hs` the 3D scene.
- `web/`: the page, sounds, models and maps.
- `test/`: the acceptance tests, and the end-to-end test that plays the built site in Chromium.
- `nix/`: the build.

`nix develop` has GHC, cabal and HLS. All of the code builds natively, so `cabal build` and `cabal test` work there.

Maps are made in [TrenchBroom](https://trenchbroom.github.io/): see [editor/README.md](editor/README.md).

Every push to `main` is deployed to GitHub Pages by `.github/workflows/deploy.yaml`.

## Credits

The code is under the [GPL 3](LICENSE.txt). The sounds, the font and what else is listed here have licenses of their own:

- [Google Sans](https://github.com/googlefonts/googlesans) by The Google Sans Project Authors
  ([OFL 1.1](web/fonts/OFL.txt)), the font: `web/fonts/google-sans.woff2`. Changed: only the
  characters and weights the game needs.
- [Crow Caw](https://opengameart.org/content/crow-caw) by zeroisnotnull
  (CC0), the orb pickup sound: `web/sounds/crow_caw.wav`.
- [Lun.wav](https://freesound.org/people/HuntersCrossbow/sounds/156058/) by
  HuntersCrossbow ([CC BY-NC 3.0](https://creativecommons.org/licenses/by-nc/3.0/),
  so not for commercial use), the sound of finishing the course:
  `web/sounds/lun.mp3`. Changed: converted to MP3.
- [Symphonic Choir Arpeggio - I - Variation II](https://freesound.org/people/GregorQuendel/sounds/685055/)
  by GregorQuendel ([CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/),
  so not for commercial use), the GA, launch and bhop sounds:
  `web/sounds/ga.wav`, `web/sounds/launch.wav`, `web/sounds/launch_full.wav`
  and `web/sounds/bhop.wav`. Changed: the opening is
  evened out into a smooth swell, and short pieces are overlapped into chords, some
  of them an octave or two up or down. The bhop sound is a single note.
- [Wine glass clink deeper.wav](https://freesound.org/people/lmr9/sounds/178178/)
  by lmr9 (CC0), the checkpoint sound: `web/sounds/checkpoint.wav`. Changed: louder,
  a semitone lower, it dies away faster, and it has an echo.
- [144BPM_Frigid_Loops_Blacksmith52_choir](https://freesound.org/people/Blacksmith52/sounds/852135/)
  by Blacksmith52 (CC0), the glide sound: `web/sounds/glide.mp3`. Changed: the end
  blends into the start, so that it loops cleanly, and converted to MP3.
