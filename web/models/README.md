# Models

Models made in Blender, loaded by `web/index.html` before the game starts.

| File | What it is |
|---|---|
| `wand.glb` | The wand in the bottom-right corner of the view. |

## Making the wand

1. Model the stick in Blender standing up: the end you hold at the origin,
   the tip pointing up (+Z).
2. Mark the tip, where the glow and the beam start (see below). Without a
   mark they start at the top of the model.
3. Size doesn't matter: the game scales the model so the tip is always as
   far from the hand.
4. Colours don't matter either: the game paints the wand the colorscheme's
   wand colour. Keep it low-poly (a few hundred triangles is plenty).
5. File > Export > glTF 2.0, Format: **glTF Binary (.glb)**. Keep
   Transform > +Y Up on (the default). If you tick Include > Limit to:
   Selected Objects, select the tip's empty too, or it is left out.
6. Save it here as `web/models/wand.glb`.

Then `git add web/models/wand.glb` (Nix only sees files git knows about) and
`nix run`. If there is no wand, the browser console says why it didn't load.

### Marking the tip

1. In Object Mode, put the 3D cursor on the tip: click the tip with
   Shift + right click, or select the tip's vertex in Edit Mode and press
   Shift + S > Cursor to Selected.
2. Add > Empty > Plain Axes (Shift + A). It appears at the 3D cursor.
3. Rename it `Tip` (F2, or double-click it in the Outliner). Any name starting
   with "tip" works, so `Tip.001` is fine too.

It can be parented to the stick or not; the game only uses where it is.
The wand can be crooked: the game aims the last fifth of it, up to the tip, at
the crystal.
