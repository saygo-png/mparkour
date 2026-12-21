# Making courses in TrenchBroom

Courses are Quake `.map` files in `web/maps/`, made in
[TrenchBroom](https://trenchbroom.github.io/). The game reads them with
`src/Mparkour/MapFile.hs`. This folder has what TrenchBroom needs to know the
game: its game config and entity definitions (`mparkour/`) and the textures
(`textures/mparkour/`).

## Setting it up

1. Install TrenchBroom from [Flathub](https://flathub.org/apps/com.kristianduske.TrenchBroom)
   or its [releases](https://github.com/TrenchBroom/TrenchBroom/releases).
   It isn't in nixpkgs.
2. Give TrenchBroom the game config: link `editor/mparkour` into its user
   `games` folder, so it stays up to date with the repository. On Linux that
   folder is `~/.TrenchBroom/games` (`ln -s "$PWD/editor/mparkour"
   ~/.TrenchBroom/games/mparkour`). Elsewhere, or under Flatpak, open
   *Preferences*, *Game Configuration*: the folder button under the list of
   games opens it. Restart TrenchBroom.
3. In *Preferences*, *Game Configuration*, pick *mparkour* and set its game
   path to this `editor` folder. That is where TrenchBroom finds the textures.
4. Open `web/maps/ground-run.map`, or start a new map for *mparkour* in the
   *Standard* format, and save it in `web/maps/`.

To play while you edit, run `nix run .#dev` in the repository and open
http://localhost:8000 (`?map=NAME` for `web/maps/NAME.map`). Every save shows up
in the game within a moment, where you stand. If the map has a mistake, the
game says what and on which line, and keeps the last good version.

## Building a course

**Scale.** 32 map units are a metre, and z is up. The player is 1.8 m tall
(58 units). The course runs along TrenchBroom's +y (the game's forward).

**Solids.** Every brush is solid, drawn and collided exactly as it is. Its
texture says what it is:

| Texture | In the game |
| --- | --- |
| `mparkour/ground` | Ground: standing on it outside a checkpoint circle sends you back. The floor and most obstacles. |
| `mparkour/slippery` | Slippery: holds you up but never sends you back; you slide off. A brush with this on any face is slippery. |

Anything else counts as ground. Brushes in groups and layers are solids too.

**Entities.**

| Entity | What it is | Keys |
| --- | --- | --- |
| `checkpoint` | A flat circle on the ground. Put its origin (the bottom of its box) on the ground. | `number`: 1 is the start, then 2, 3 and so on. `radius` in metres (2.8). `ga`: GAs allowed until the next checkpoint, a number or `unlimited` (1). `hint`: shown in the section. |
| `bot` | A GA target, with no collision. Its origin is the crystal's centre. | |
| `orb_refresh` | Gives a GA back and resets the cooldown. | `radius` in metres (1.2) |
| `orb_required` | Must be collected before a checkpoint counts. | `radius` in metres (1.5). `checkpoint`: the number of the checkpoint it opens. |
| `trigger_kill` (brush) | A kill zone: touching it sends you back. Texture it `mparkour/kill`. | |
| `worldspawn` | The map itself. | `name`: the course's name. |

The radius keys are in metres; the boxes TrenchBroom draws for them are the
default sizes, not the radius you set.

**Checking it.** `cabal test` loads `web/maps/ground-run.map` and replays
`test/CourseRuns.hs` on it, so a change that makes a section impossible fails.
For a new course, play it with `nix run .#dev`.

If TrenchBroom doesn't show the entities, load `editor/mparkour/mparkour.fgd`
in the entity browser's settings (the definition file it uses is saved in the
map).
