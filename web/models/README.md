# Models

Models made in Blender, loaded by the game at run time. Each one is optional:
without its file the game draws its own.

| File | What it is |
|---|---|
| `wand.glb` | The wand in the bottom-right corner of the view. Without it, the built-in branchy stick. |

## Making the wand

1. Model the stick in Blender standing up: the end you hold at the origin,
   the tip pointing up (+Z).
2. Optionally add an empty (Add > Empty > Plain Axes) named `Tip` where the
   glow and the beam should start. Without one they start at the top of the
   model.
3. Size doesn't matter: the game scales the model so the tip is as far from
   the hand as the built-in stick's.
4. Colours come from each material's Base Color, textures included. Keep it
   low-poly (a few hundred triangles is plenty).
5. File > Export > glTF 2.0, Format: **glTF Binary (.glb)**, with
   Include > Limit to: Selected Objects if the scene has other things in it
   (select the `Tip` empty too). Keep Transform > +Y Up on (the default).
6. Save it here as `web/models/wand.glb`.

Then `git add web/models/wand.glb` (Nix only sees files git knows about) and
`nix run`. If the wand is still the stick, check that `wand.glb` is in
`models/list.json` of the built site; if it is, the browser console says the
model didn't load.
