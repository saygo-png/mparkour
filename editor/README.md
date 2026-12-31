# Making courses in TrenchBroom

Courses are Quake `.map` files in `web/maps/`, made in
[TrenchBroom](https://trenchbroom.github.io/). The game reads them with
`src/Mparkour/MapFile.hs`. This folder has what TrenchBroom needs to know the
game, all in `mparkour/`: its game config, entity definitions and textures.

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
   path to that same `editor/mparkour` folder (or the link to it). TrenchBroom
   finds the textures in its `textures/mparkour`.
4. Open `web/maps/ground-run.map`, or start a new map for *mparkour* in the
   *Standard* format, and save it in `web/maps/`.

To play while you edit, run `nix run .#dev` in the repository and open
http://localhost:8000. Every save of the map you play shows up in the game within a moment,
where you stand. To get a new map into the map selection, start `nix run .#dev` again. If the map has a mistake, the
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

**Sections.** Each section of the course is a layer. It holds the checkpoint the section starts
at, and the crystals and orbs on the way to the next one. The order of the layers in the
*Map* inspector, from top to bottom, is the order of the checkpoints. Walls and platforms can go
in any layer, but in their section's you can hide or isolate the whole section. A layer
without a checkpoint is only scenery.

To add a section, press `+` under the list of layers, and move the new layer to its place with the
arrows. It is now the active layer, where new and pasted objects go. A duplicated object
(`Ctrl+D`) stays in the layer of the original.

**Starting from a procedural map.** Play one in the game, then click *Export to TrenchBroom* on the *Procedural* page
and put the file in `web/maps/`. The ground's layer is locked. TrenchBroom notes that brushes have non-integer
vertices, as most of them are turned; that is fine.

**Entities.** Checkpoints and orbs are brushes, so what you see in the
editor is their real size: the game takes their place and size from the box
around the brush. A cylinder looks most like them (copy one from
`ground-run.map`), but any brush works.

| Entity | What it is | Keys |
| --- | --- | --- |
| `checkpoint` (brush) | A flat circle on the brush's bottom, as wide as the brush. Texture it `mparkour/checkpoint`. | `ga`: GAs allowed until the next checkpoint, a number or `unlimited` (1). `hint`: shown in the section. |
| `orb_refresh` (brush) | A sphere in the middle of the brush, as wide as it. Gives a GA back, which still waits for the cooldown. It is hidden until the player is one section away, and gray and impossible to pick up while they aren't in its section. Texture it `mparkour/orb`. | |
| `orb_required` (brush) | The same, but it must be collected before the next checkpoint counts. | |
| `crystal` (point) | A place for the crystal, the GA target, with no collision. Its origin is its centre. | `orbs`: how many refresh orbs to pick up in its section first (0). |
| `trigger_kill` (brush) | A kill zone: touching it sends you back. Texture it `mparkour/kill`. | |
| `worldspawn` | The map itself. | What the map selection shows. `name`: the course's name. `description`: a sentence about it. `difficulty`: a level of the [community's scale](https://mercyparkour.codes/extras), from Beginner to Super Expert. |

There is only one crystal. It moves to the place for the current checkpoint and
the refresh orbs picked up since, or stays where it was if there is none; the
other places show in gray and can't be used, and those more than one section
ahead are hidden. In free mode, after the last
checkpoint, all of them can be used; put a crystal in the last checkpoint's
layer to have it only there. Two crystals in a layer can't have the same `orbs`.

**Preview.** The map selection shows the map live, from the start toward the
second checkpoint. Reload the page to see changes there.

To turn a brush into a checkpoint or an orb, select it and pick the entity
from the right-click menu (*Create Brush Entity*).

**Keeping it fast.** The game checks the player against every solid brush
in every tick of the sim, so the brushes near where you stand and slide cost the
most. Drawing cost hardly depends on the map: each texture's brushes are
merged into one mesh.

- Brush count matters a little: every brush gets a quick box test each tick.
  A few hundred is fine. Make a long wall or floor one brush, not a row of
  tiles.
- Touching brushes matter most: each brush you actually touch costs a full
  contact search, so standing on a seam where three brushes meet costs three
  times as much. Keep checkpoint floors and slippery tops you slide along
  free of seams where you can.
- Fewer faces are cheaper. A box (6 faces) is best. A solid 16-sided
  cylinder costs about three times as much to touch as a box.
- Curves: build an arc from as few pieces as look right (8 to 12 for a half
  circle), and let neighbouring pieces meet rather than overlap.
- Slanted, rotated and curved pieces are fine: a cheap test throws them out
  when their bounding box overlaps you but they don't.
- Kill zones are checked like solids. Keep them few and simple.
- Checkpoint walls and orbs are see-through, so many of them stacked behind
  each other on screen cost some drawing. A normal course is far from that.

**Checking it.** `cabal test` only checks that every map in `web/maps/`
loads, so the other courses can change freely; play them with `nix run .#dev`. The
recorded runs in `test/CourseRuns.hs` play `web/maps/test-course.map`, a test
map that stays as it is.

If TrenchBroom doesn't show the entities, load `editor/mparkour/mparkour.fgd`
in the entity browser's settings (the definition file it uses is saved in the
map).
