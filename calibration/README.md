# Comparing with Overwatch

You play Mercy on Workshop Expanse while two logs run: your inputs, and what Overwatch
does with them. The replay then plays the same inputs in the game's sim, in a copy of that
scene, and shows where the two flights part.

## Recording

1. Create a custom game on Workshop Expanse. In the Workshop, delete any old rules and
   paste `workshop.txt`. Turn on the Workshop Inspector's log file.
2. Start the input recorder (Linux only; it reads the keyboard and mouse directly, which
   needs root):

   ```sh
   nix build .#record-inputs
   sudo result/bin/record-inputs
   ```

3. In the game, press Interact, play, and press Interact again to stop. Stand still for a
   second now and then: each flight is compared from one standstill to the next.
4. Press Ctrl+C in the recorder. Use one input file and one log file per match.

Reload puts you back at the start, 20 m from the Mercy bot. Crouch + Reload moves the start
to where you stand. The bot hovers 10 m up; Crouch + Interact, while not recording, moves it
to 15, 0 and 5 m.

The input file has a line for every press, every release with how long the key was held,
every mouse movement and every turn of the wheel, in milliseconds since 1970. It records
every key you press, in any window, so don't type passwords meanwhile.

## Replaying

```sh
cabal build lib:mparkour
cabal exec -- runghc calibration/Replay.hs INPUTS WORKSHOP-LOG
```

It lines up the two clocks by the key presses, prints how far apart each flight gets,
and writes every sample of both flights to `replay.csv`. `bindings` in `Replay.hs` has
the Overwatch keys.

`workshop.txt` is compiled from `workshop.opy` with [OverPy](https://github.com/Zezombye/overpy):
`npx overpy compile -i workshop.opy -o workshop.txt`.

## Automatic experiments

`experiments.in.opy` flies Mercy by itself through a list of short trials that each change one
thing, and logs every flight. `gen.py` holds the lists:

```sh
(cd calibration && python3 gen.py 2)   # writes experiments-2.opy and trials-2.txt
npx overpy compile -i calibration/experiments-2.opy -o experiments-2.txt
cabal exec -- runghc calibration/Experiments.hs LOG calibration/trials-2.txt   # how far apart each trial gets
cabal exec -- runghc calibration/Experiments.hs LOG calibration/trials-2.txt 7   # every sample of trial 7
cabal exec -- runghc calibration/Experiments.hs sync LOG calibration/trials-2.txt   # where single steps differ
cabal exec -- runghc calibration/Experiments.hs --fake calibration/trials-2.txt   # such a log, from the sim
```

Lists 6 and 7 are two long flights with seven GAs each, to see whether the two games drift apart. Every look and target is
planned with our sim beforehand, so nothing pulls the flight back on course. Each is flown twice, which shows how much
Overwatch itself varies.

```
(cd calibration && cabal exec -- runghc Experiments.hs flights > flights.txt && python3 gen.py 6)
```

Lists 8 to 12 measure the techs of AGENTS.md section 7.1: cancelled and backwards slingshots, launches out of crouch GAs
and crouchless crouch GAs (8), getting the bhop back and fast bhops (9), the sit emote, rolls on flat ground and standing
still in the air (10), a wall (11: bounces, propjumps, instant superjumps, edges, the sit emote off a ledge) and a slope
(12: the slant jumps). 11 and 12 run on any map, on what the player aims at when they press Interact. They log the shape
of that place too, and complain if it doesn't fit. `Experiments.hs` can't replay those two.

`sync` starts every step from Overwatch's own state, so a wrong rule shows up only where it acts.
Paste the compiled script into a custom game on Workshop Expanse, start the match, press Interact
and don't touch anything. A Workshop log ends at 200 KB, so a list can have about 3600 lines.

## Slippery surfaces

`slippery/` measures the slippery surface the player aims at, on any map. `gen.py` writes `slippery.opy`, which OverPy
compiles for the Workshop. `fit.py` and `fit2.py` find its slopes in the log, and `export.py` and `Roof.hs` repeat the
trials on those slopes in our game.
