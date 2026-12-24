# Mercy Parkour: Rules-First Design Spec

## Background: what Mercy parkour is

Mercy parkour is a community-made game type from Overwatch. Players use Mercy's movement kit, mainly her
GA dash, to cross obstacle courses. It is not an official mode: the courses are built
with the game's custom-game scripting tools and shared as codes.

- The course is a series of checkpoints on flat ground. Standing on the ground anywhere except inside the
  current or next checkpoint circle returns you to the last checkpoint (section 10). Kill zones do the
  same.
- GA locks onto a target and flies you to it. In a real match the target is an ally. In parkour the target
  is a "crystal" that moves to the next spot on the course as you progress (section 10).
- The skill is chaining techniques around GA. The community has named dozens of them (slingshot,
  superjump, bunnyhop, propjump and others), and each checkpoint is designed around one or more of them.
- Each checkpoint section allows a limited number of GAs, usually one (section 10). Refresh orbs give one
  back and reset the cooldown mid-air, and some orbs must be collected before the next checkpoint counts.
- Courses usually have a timer for speedruns, per-level hints, and several players running the same course
  in parallel without interacting.

This project recreates that game as a standalone game, using the same movement rules. The game is 3D and
first-person: the camera has pitch and yaw, the world is 3D collision geometry, and where the player looks
matters to several techs.

---

## 1. Design targets

- **Web browser.** Runs on ordinary hardware without installation.
- **High framerate over fidelity.** Aim for 144+ fps (6.9 ms per frame; 240 fps is 4.2 ms). Tech timings
  are tight, so smoothness and input response come before visual detail.
- **Low-fidelity graphics.** Flat or simply lit low-poly geometry, few materials, no post-processing, no
  real-time shadows. Crystals, orbs, checkpoints and kill zones must be instantly recognisable.
- **What you see is what you collide with.** Every model and every piece of environment has an exact
  collider: the visible shape is the collision shape (section 4). There are no hidden hitboxes, no
  invisible walls and no decorative solids in reach.
- **Single player now, multiplayer later.** No networking code yet, but the architecture must not block it
  (section 12).

Starting budgets (adjust after measuring on a mid-range laptop):

| Item | Budget |
|---|---|
| Sim step | under 0.1 ms per tick |
| Render per frame | under 4 ms |
| Draw calls | under 100 |
| Per-frame allocations | none in the sim or render loop |

---

## 2. Principle and terminology

Do not implement techs. Implement a small set of movement rules and treat every tech as a test the rules
must pass. If a tech fails, a rule is wrong or missing. Fix the rule, never add `if tech == X`.

Tech names follow mercyparkour.codes/tech. Tags:
- [SITE] = stated on a tech page. [USER] = from the project owner's knowledge of the game.
  [measured] = from Workshop logs of Overwatch (section 9). [HYP] = my hypothesis, verify by measurement.
  Unmarked = my design or a published figure.
- The tech pages give almost no timings, so all numbers are tunable starting values.

Definitions [SITE]:
- Slingshot (sling): press JUMP while in GA. You launch along the direction you are looking.
- Superjump (sj): press CROUCH while in GA. You launch upward.
- Cancel GA: release the GA key.
- Glide: hold jump in the air to slow your fall.

Default inputs (all rebindable): GA = Shift (hold to fly, release to cancel), jump/glide = Space,
crouch = C, beam = left click, move = WASD, look = mouse, R = back to the last checkpoint, Shift+F+E =
restart the whole run. Ctrl is avoided because it collides with browser shortcuts such as Ctrl+W. [USER]
A setting makes GA a toggle: one press starts or buffers it, the next cancels it. It is the default on phones. [USER]

---

## 3. Constants

Keep all of these in one config file.

| Parameter | Start | Note |
|---|---|---|
| Sim rate | 62.5 Hz fixed | Overwatch's tick; independent of render rate (section 4) [measured] |
| Capsule | 1.8 m tall, 0.5 m radius | [HYP] |
| Run speed | 5.5 m/s, 10% less backwards | [measured] |
| Ground friction, then acceleration | 82.5, 192.5 m/s² | [measured] |
| Gravity, jump velocity | 17.5 m/s², 6 m/s | [measured] |
| Air acceleration, drain above run speed | 19.25 m/s², 1.925/s | see section 4 [measured] |
| Fastest fall, gliding | 30 m/s, 2 m/s | see section 4 [measured] |
| GA range / speed / cooldown | 30 m / 17 m/s / 1.5 s | speed [measured], see 6.1 |
| GA start acceleration | 850 m/s² | full speed on the second tick [measured] |
| GA facing cone | 14.5 degrees to any side | [measured] |
| GA end window | from about 7 m/s until landing | air control, see 6.1 [measured] |
| Crouch | 0.44 m lower, easing at 28/s | see 5.1 [measured] |
| Launch speed, full charge, boost | 11 to 17 m/s (20.4 straight up or down), 1 s, 0.99 s | see 6.2, 6.3 [measured] |
| Wall restitution | MEASURE | |
| Beam range, LOS-loss grace | 15 m, 1.5 s | grace [SITE] |
| GA buffer | while GA is held | GA starts the first tick a target and the cooldown allow (6.1) [USER] |

---

## 4. Physics basics

- 3D kinematic capsule, collide-and-slide against 3D geometry. You own the velocity vector; each phase
  requests a desired velocity and the player accelerates toward it with a per-phase limit.
- **Fixed-timestep sim, decoupled from rendering.** Render at the display rate and interpolate between the
  last two sim states. Some behaviour depends on tick granularity, so the sim rate is a constant of the game and
  must not follow the monitor. If measurement shows the original behaves according to its own tick rate, pick
  yours to match.
- **Timing windows (tech windows) are in milliseconds**, so feel is identical at any display
  rate.
- **Collision response** keeps the tangent velocity and reflects a fraction of the normal velocity when the
  normal speed is above a threshold (otherwise zeroes it). Capsule contacts with corners and edges give
  slanted normals, so bounces go up and sideways without extra rules.
  Ground contacts are the exception: they push straight up and only remove vertical velocity, so standing
  still on an edge or a slope never slides you (a slanted edge normal would otherwise nudge you outward
  every tick under gravity alone).
- **Fast movement:** GA and slingshots are fast, so use swept capsule tests or sub-steps to avoid
  tunnelling.
- **Falling and gliding:** going up, only gravity acts. Going down, a drag grows with the square of the speed:
  the acceleration is `-g * (1 - (v / top)^2)`, where `top` is 30 m/s, or 2 m/s while jump is held (the glide).
  In one tick the drag takes no more than the whole speed of the player, sideways included. Pressing jump in a
  fast fall can so throw the player up a little. Horizontal motion is unaffected. [measured]
  Holding jump after a launch keeps a sling or superjump from dropping early. [SITE]
- **Air control:** the movement keys accelerate the player toward `wish * fastest`, where `fastest` is the run
  speed or the current speed, whichever is higher. When the wish is less than 90 degrees from the velocity, that
  only sets the direction: the speed goes up by the full acceleration, up to `fastest`. In sharper turns the
  player slows down. Before that, speed above the run speed drains by 1.925/s of what is above it. [measured]
- **On the ground** friction slows the player down first, then the keys accelerate them, both at a constant rate
  and up to the run speed. [measured]

### Exact colliders

Techs such as Roll, Wall Bounce, propjump and Stuck depend on exactly where an edge or corner is, so the
collision shape must be exactly the shape the player sees.

- **One source of truth.** Each solid is a single record in the level data (shape, transform, size,
  material). The renderer builds the visible mesh from that record and the physics builds the collider from
  the same record. Colliders are never authored separately.
- **Collider = model.** For every solid thing (platform, wall, ramp, pillar, prop, cloud, moving element),
  the collision shape equals the drawn shape, with no padding, shrinking or simplification.
- **Crystals have no collision.** They are GA targets only: the player, GA flight and launches pass through
  them, and they don't block line of sight. [USER]
- **Primitives first.** Build solids from boxes, cylinders, spheres, capsules, wedges (ramps) and convex
  hulls, which have exact collision and cheap sweeps. A free-form triangle mesh is allowed only if the
  collider uses those exact triangles (for example through a static BVH), never a simplified copy.
- **No decoration in reach.** Anything drawn inside the playable space is solid. Scenery that is not solid
  must be out of reach (beyond the kill zones and the course bounds), not just un-collided.
- **Trigger volumes are what they look like.** Checkpoints are drawn as the flat circle they trigger on
  (section 10). Orbs are drawn as the same sphere they trigger on. Kill zones are drawn as their exact
  volume.
- **Line of sight uses the same geometry.** GA targeting, beam line of sight and propjump obstruction all
  query the same colliders (crystals excluded), so what blocks your view blocks GA.
- **The player is the exception that is also exact.** The player collider is the capsule (3). Any visible
  player model, including ghosts in multiplayer, is drawn as or inside that capsule, so it never claims more
  space than it has.

---

## 5. Tick order (part of the ruleset)

1. Read timestamped input events (sub-frame times from the event timestamp, not polled key states) and
   resolve them in timestamp order. Never reorder events that arrive in the same buffer window.
2. Ease the crouch height (5.1).
3. Update GA: start, end window, arrival, cancel, expiry. GA start reads the motion from step 2.
4. Compute desired velocity for the current phase.
5. Integrate: accelerate, apply gravity and the drag of the fall.
6. Move and collide.
7. Landing jump check (5.2), then ground contact removes leftover downward velocity.
8. Friction applies only if the player started the tick grounded and did not jump.
9. Triggers: checkpoints, orbs, kill zones.

"A slightly before B" techs (crouch before GA, GA release before jump) need no detection code. The
second event simply sees the state the first one left behind.

### 5.1 Crouch

- Holding crouch on the ground eases the capsule height down 0.44 m (28/s, so about 0.1 s); letting go eases it
  back up if there is room. The feet stay put and the velocity never changes. [measured]
- No crouching in the air. In GA, crouch is the superjump (6.3). [USER]
- **The body keeps the motion it had when GA starts.** While the height eases, the body is moving down (or
  up). GA carries 1.145 times that speed along, at most 3.93 m/s, until it stops pulling: the body is displaced
  by it every tick, on top of the velocity. The velocity itself doesn't include it. [measured]
- In GA the rest of the crouch pulls the feet up, so the body can sink that much deeper. [measured]
- That one rule gives:
  - Crouch GA: crouch and GA nearly together. The body keeps sinking, so the flight is pressed onto the ground
    and passes under things like doorframes. GA steers ever more steeply up at its stop, so it ends in a hop.
  - GA from a settled crouch: the height no longer moves, so it flies like a plain GA.
  - Reverse crouch GA: stand up and GA nearly together. The flight is lifted, then comes down steeply.
  - The effect fades with the easing.
- A pulling GA keeps the stance it started in, so the camera stays low for the whole crouch GA. [USER]

### 5.2 Landing jump (bunnyhop)

- One stored bhop. Standing on any safe surface stores it. A jump from the ground uses it up, so a
  ground jump never gives a bhop. Walking off a ledge, a GA from the ground, a sling or a cancel all keep
  it. [USER]
- On the landing tick, if a bhop is stored and jump is held, jump immediately, skip friction and use it.
  Horizontal speed carries over, and the landing does not kill. [SITE]
- Only one per stored bhop: the next landing with jump still held is a normal landing (a death on kill
  ground). A landing during GA flight never bhops; a landing while GA coasts does.
- Bhop Reset comes out of this with no extra rule: touch a safe surface (a slippery prop or slab) between two
  landings and the bhop is stored again. [USER]

---

## 6. GA

### 6.1 Flight

- Start: GA key down, valid target, cooldown ready, and a GA left in this section (10). Latch the target.
- GA buffer: while the GA key stays held, GA starts on the first tick a target is under the crosshair and
  the cooldown allows it. Releasing the key or respawning drops the buffered GA. [USER]
- GA blends from the player's current velocity toward the flight direction, and carries along the motion of a
  crouch in progress (5.1). [SITE, measured]
- While GA pulls, it steers toward the target with high acceleration. The direction ignores the camera and the
  movement keys. [USER, measured]
- End window: once GA stops pulling, the player falls and keeps about 7 m/s, with GA still active. This is the
  dip that late slingshot and late superjump exploit. [SITE] The movement keys turn the flight relative to the
  camera with the normal air control, so holding forward and looking to the side bends the end of a GA. It
  bends only sideways, never up or down. [USER, measured]
- GA flies to a fixed point and steers at it from wherever it is. For a target on the player's level that point
  is 3.7 m short of the target and 0.5 m higher than the player. Every metre of height between them brings it
  0.5 m closer, until it is right at the target. Every metre that the player starts above the target raises it
  by 0.1 m. [measured from 10 m below to 10 m above; HYP for less than 10 m below]
- Velocity to the side of the flight fades out over the first 0.2 s. [measured]
- The speed falls from 17 m/s to the arrival speed over the last 4 m, in proportion to the distance left. The
  arrival speed is the current speed with its horizontal part held to 7 m/s and its vertical part to 5 m/s, and
  at most 8 m/s: 7 for a level GA, 8 for one that climbs at 45 degrees, 5 straight up. [measured]
- Arrival: once GA has gone past that point it stops pulling, and a tick holds the velocity to 7 m/s
  horizontally and 5 m/s vertically. The end window follows. A crouch GA ends going up, so its hop peaks near
  1.2 m. [measured]
- GA ends on key release, on landing during the end window, or on a launch action. The cooldown starts when
  it ends, or after a launch when the boost ends (6.3). [measured]
- Flight is blocked by collision. If an obstacle blocks it, the player stays in GA pushing against it.

### 6.2 Charge

- Charge rises while GA is active. A fuller bar launches higher and farther. [SITE]
- Charge starts to grow two ticks into GA and is full a second later. [measured] This explains propjump (charge
  builds while pressed against an obstacle) and crouch GA (a longer flight charges more).

### 6.3 Actions during GA

- Jump (slingshot): the velocity becomes `normalize(look + lift * up) * speed`, using the look direction at the
  press. `lift` goes from 0.5 to 0.6 with the charge. `speed` goes from 11 to 17 m/s with the charge when looking
  ahead, and from 10.2 to 20.4 m/s when looking straight up or down (89 degrees), and in proportion to the
  pitch in between. [measured]
- Crouch (superjump): the same as a slingshot that looks straight up. [measured]
- Gravity, drag and the keys act from the tick after the launch. Jump held then glides, so a slingshot straight
  down only falls fast when jump is let go at once, as a turn of the wheel does. [measured]
- Both start a boost of 0.99 s. Until it ends, holding GA keeps the air drain away (section 4). Releasing GA
  lets it act and cuts nothing off. [measured]
- GA held through a launch starts the next GA as soon as the cooldown is over and a target is faced (6.1).
  [measured]
- Releasing GA with no action (Cancel GA): end GA, keep the velocity, start cooldown. [measured]
- Cancel GA Slingshot / Superjump differ from a cancelled sling only by event order: release first, then
  the action (GA already ended, so there is no launch), versus action first, then release (a sling that
  drains).

### 6.4 Targeting and beam

- Valid target: anchor in range with line of sight, always ranked as Overwatch's "GA Target Priority"
  setting does with Prefer Facing: the faced crystal, or else the beamed one. [USER]
- A beam-attached target stays valid without line of sight until the beam breaks, 1.5 s after losing sight
  or range. [SITE]
- A target latched at GA start stays valid for the same grace period, which is what Beamless Propjump
  needs. [HYP]

---

## 7. Techs from the rules

Y = falls out of the rules, L = likely but needs tuning, D = needs a designed rule, S = skip or add later.

| Tech | Source of the behaviour | Status |
|---|---|---|
| Slingshot, Superjump | 6.3 | Y |
| Backwards Slingshot | GA ignores the camera in the main phase; sling uses look direction | L |
| Late Slingshot / Superjump | end window and charge peak (6.1) | L |
| Cancel GA Slingshot / Superjump | event order + air drain | L |
| Bunnyhop, GA Cancel Bhop | landing jump (5.2) | Y |
| Pseudo Bunnyhop, Bhop Reset | sling velocity into a landing jump; touching a safe surface stores the bhop again (5.2) | Y |
| Crouch GA (bhop / sling / sj), Walking Slant Jump, Reverse Crouch GA | motion of the crouch carried into GA (5.1) | Y |
| Propjump, Beamless Propjump | beam/latch + blocked flight + charge over time | L |
| Instant Superjump | very short GA that keeps its speed when released, target above | L / D |
| Wall Bounce, Roll | collision response against exact edges and corners | L, Y |
| Cloud Jump / Bounce | bounce volume | D |
| Stuck / Balances | collision edge case + launch timer | D or S |
| Ghost GA, Sit Emote | stale target latch; emote state leaking into grounded flag | S |
| Superjump Rez, Sling Rez | adds a rez interaction | S |

Only D and S rows get explicit mechanics, and only deliberately.

---

## 8. Acceptance tests

A test is a tiny scene, a timestamped input script and an expected outcome class. Run all tests whenever a
constant changes. Repeat each test with its inputs shifted by +/- N ms; the pass rate is the tech's
difficulty (hard techs narrow, easy techs wide). Scripts use the same input format as run replays
(section 12).

```
slingshot_basic:        GA to a raised crystal across a gap, JUMP at t=0.45, hold GA -> lands on the checkpoint.
cancel_order:           GA up then JUMP (2 frames) vs JUMP then GA up -> clearly different distances.
crouch_moves_nothing:   CROUCH and release on the ground -> the feet and velocity never move, only the eyes.
crouch_ga_matches_overwatch: the recorded spot, CROUCH then GA -> skims the floor, then hops to about 1.2 m.
crouch_window:          sweep the delay between CROUCH and GA -> the effect fades out; a settled crouch does nothing.
reverse_crouch_ga:      release CROUCH then GA -> flies higher than a plain GA.
crouch_ga_under_doorframe: a low beam blocks a plain GA, a crouch GA passes under it.
slant_jump_eq_crouch:   step down while pressing GA -> trajectory close to crouch GA.
camera_end_window:      hold FORWARD and look away while GA pulls (no effect) vs after it stops (turns sideways, never up/down).
late_sling_gain:        JUMP at several points in the final part of the flight -> launch peaks inside the end window.
bunnyhop_speed:         walk off a ledge, hold JUMP through landing -> horizontal speed after >= 0.9 * before.
propjump_height:        beam click, GA into a wall, CROUCH on contact -> large vertical gain, charge > 0 on contact.
wall_bounce_speed:      sling into a wall at 30 degrees -> speed after >= 0.7 * before, direction follows the look direction.
collider_matches_model: for every solid in a level, the render mesh and the collider come from the same record;
                        sample points on the drawn surface and confirm a probe stops exactly there (no gap, no overlap).
no_invisible_walls:     sweep the player through empty space inside the playable bounds -> never blocked.
```

---

## 9. Calibration against Overwatch

Use Workshop logging (position, velocity, camera direction per tick) on an empty map. Fit constants and pick
between hypotheses; do not copy trajectories. Record the game version with the data.

1. Normal jump: g and jump velocity. Done (3).
2. Plain GA at 5, 10, 20 and 30 m: speed profile, total time, the arrival dip. Done from 10 to 29 m, for targets
   on the player's level, below, and 10 m above (6.1). Targets a few metres above are open.
3. Camera turned during the last part of the flight. Done with forward held: no effect until GA stops pulling,
   then normal air control (6.1). With no movement key held the camera does nothing. [USER]
4. Crouch press and release on the ground. Done: the body moves and the velocity stays the same (5.1).
5. Sweep the crouch-to-GA delay. Done: the effect fades with the height easing (5.1).
6. Blocked GA: whether it charges like a flying one.
7. Slingshot and superjump at several charge levels: launch speeds and the curve. Done (6.2, 6.3).
8. Velocity just before and after releasing GA. Done: it stays the same (6.3).
9. Slingshots into walls at several angles: restitution and threshold.
10. Landing jump with and without glide held: horizontal speed carry-over. Done: it keeps all of it.

---

## 10. Checkpoints and levels

- A level is a list of solid records (section 4, "Exact colliders") plus trigger records. The renderer and
  the physics are both generated from this one list.
- Surfaces come in two kinds. [USER]
  - Ground: the floor and most obstacles (walls, pillars, roofs). Standing on Ground outside the current or
    next checkpoint circle returns you to the last checkpoint, also on top of a wall. Touching it from the
    side is safe. Old, completed checkpoints count as ground.
  - Slippery: holds you up but never returns you. You stay in the air state on it: no friction, no jump
    or crouch, air control as usual, so any sideways speed carries you off and balancing on it is hard.
    Touching it stores a bhop (Bhop Reset). Courses use it, for example on a wall top, to make you come in
    straight.
  Touching Ground while a GA is active (flight or coast) never returns you. Only standing on it after the
  GA has ended does. Checkpoints and required orbs work as usual. [USER]
  Kill zones also return you, anywhere. [USER]
- Checkpoint: a flat circle on the ground, radius per checkpoint (2.8 m on the main course). It counts only
  when you land on the ground inside it, not while passing above it. It is drawn as the circle plus a short
  cylinder wall whose colour fades upward to 10% opacity. [USER]
- Reaching a checkpoint resets the GA cooldown at once. A GA still active then ends without a cooldown. [USER]
- GA limit per section: each checkpoint sets how many GAs the section after it allows: a number (1 by
  default, which about 95% of levels use) or unlimited. Respawning refills it. [USER]
- One crystal per player, the only GA target. The level lists the places it can be, each with the checkpoint
  and the number of refresh orbs picked up since that bring it there. It moves when the player reaches a
  checkpoint or picks up a refresh orb, stays where it is if no place matches, and goes back when a respawn
  puts the orbs back. An attached beam stays on it when it moves (range and line of sight then count from the
  new place, but the move doesn't restart the 1.5 s timer, 6.4). A GA in progress doesn't change: it keeps
  flying to the place it targeted. The other places are drawn as gray crystals and can't be targeted or
  beamed. [USER]
- Refresh orbs give one GA use back and reset the GA cooldown mid-air. Required orbs must be collected
  before the next checkpoint counts: landing in it without them resets you, and the top half of the screen
  says "Pick up the orb. 0/1" (collected / needed) for 3 s. [USER]
- Free mode: after the last checkpoint, the ground no longer returns you, deaths stop counting and GA is
  unlimited until the run is restarted. All crystals are active: yellow, and usable for GA and beam. [USER]
- A checkpoint stores: position, radius, GA limit, respawn pose, required orbs, intended techs (for hints).
  Respawn is instant, with GA state, charge and cooldown reset.
- A level is valid when the intended tech script from section 8 passes and no cheaper script does.

### 10.1 Infinite mode

- A course of random sections without an end. The score is the number of checkpoints reached; the best one is
  remembered. [USER]
- Any reset (death or the reset key) ends the run. The next one starts at once, on a new course that begins the
  way the player looks.
- Every section is possible: a checker finds a way through it before it becomes part of the course. [USER]
- The checker is maths, not a simulation [USER]: a GA is a straight line, and a launch rises, falls, glides and
  falls again. It finds one GA and a slingshot or superjump that lands in the checkpoint without touching
  anything, also when the player is off by some time and angle. Liquid Haskell proves its collision maths
  [USER], and the tests play its launches in the sim.
- Sections get harder: the slack shrinks from 90 ms and 5 degrees to 30 ms and 1.5 degrees, checkpoints get
  smaller, and gaps, walls, heights and turns larger. Some may have an easier way than the intended one.
- The geometry is varied: checkpoints are on the ground and on platforms, some higher and some lower than the one
  before [USER]. Walls, windows, doors, bars, towers and pillars are in the way.
- The course is built further ahead than the fog lets the player see, so nothing appears in view. [USER]

---

## 11. Web implementation notes

- Rendering: WebGL2 is enough. Batch static geometry, instance crystals and orbs. Request a high-performance
  GPU and, where available, a low-latency canvas.
- Loop: render on `requestAnimationFrame` (it follows the monitor's refresh rate, so 144 fps needs a 144 Hz
  display). Run the fixed sim in an accumulator loop and interpolate.
- Input: pointer lock with raw (unadjusted) mouse movement, because slingshot direction depends on the look
  direction. Take timestamps from the input events.
- Window: on a PC the game plays in the browser's window. The browser's own fullscreen (F11) works and stays
  on through pausing and the settings. [USER]
- Touch: phones play too, simply: an on-screen joystick and buttons, dragging to look, no pointer lock, in
  fullscreen where the browser has it. A PC never creates the touch buttons. [USER]
- No allocations in the tick or render loop (typed arrays, preallocated vectors), to avoid garbage
  collection hitches.
- Language: the sim is small enough for any language. If it runs in wasm, keep the boundary narrow: send
  inputs in, read player state out once per frame.

### 11.1 Presentation [USER]

- Settings: a page of the menu, with mouse sensitivity, frame timing, volume, noise effects
  (off by default), rain (on by default), the colorscheme and the key bindings. Every action takes any
  number of bindings, each a key, a mouse button, or several held together.
- Maps: Play opens the map selection, a grid that has room for many maps. Each shows a preview picture that
  the build draws, its title, difficulty and whether it has been completed. Clicking a map plays it. Its
  Details button opens a sidebar beside the maps with the description, the best time and the times of past
  completed runs. The difficulties are those of https://mercyparkour.codes/extras: Beginner, Easy, Low
  Intermediate, Intermediate, High Intermediate, Hard, Very Hard, Expert, Super Expert.
- Look: a grid on the ground, all in the colours of one colorscheme. Everforest is the default; gruvbox dark,
  gruvbox light and monokai come with the game, and players can add their own in the settings.
  The wand is each scheme's closest colour to brown: the light orange in gruvbox.
- HUD: a vertical GA meter to the right of the crosshair, with an ∞ symbol while GA is unlimited. It is empty
  when no GA is left. [USER] A finish banner shows the time and that free mode is on.
- Viewmodel: a branchy wooden wand coming from the bottom-right corner. The GA beam is
  thick and comes from the wand tip. The tip glows yellow while GA is available (not in GA, off cooldown,
  uses left).
- Target hover: the crystal under the crosshair gets a soft glow around it (a halo
  behind it: vertically stretched from the side, round from right above or below). While a crystal is
  targeted, the crooked wand's tip points straight at it: a ray out of the tip hits the crystal. When a GA
  starts, the wand and the crystal wiggle in sync: the crystal rocks as seen by the player, the same from every
  direction, and spins half a turn. Its centre stays in place, so it always shows where the GA is going.
- Dissolves: orbs, crystals and checkpoints scatter into flying noise grains when they go and gather from
  them when they come (0.45 s, crystals 0.35 s, checkpoints 0.3 s). A reached checkpoint sends two waves of
  noise out over the ground, a green one and an aqua one, 0.6 s in all. Its green grains turn aqua as the
  first passes. Only the look takes time: the rules change at once. With the noise effects off, everything
  fades smoothly.
- Bhop: a green leaf on the wand shows that a bhop is stored. It grows from root to tip when one is
  stored, leans and swings as the player flies, and falls off when the bhop is used (also by a jump from the
  ground). A landing jump sends a wave of the same green out over the ground from under the player's feet, which
  keeps up with them, and the wand casts it: it strikes down and swings back.
- Rain: thin streaks fall straight down around the player. Each lands on the highest surface below it with a
  small ripple and a few droplets that jump up, so it is dry under roofs. It swells and
  calms down slowly by itself. Only a look, and meant to be calming.
- Wand sway: the wand is heavy and held in a hand. It lags a little when the player speeds up, stops, lands or
  turns, and settles slowly without swinging.
- Sounds, a serene soundscape: footsteps while walking on the ground, as gentle as a god walking on clouds
  (soft breaths of air with a hint of the GA choir, without impact or bass, fairly quiet), a GA sound (a
  choir), a pleasant glide sound (a looping choir that pauses between glides), checkpoint reached (a
  clink of a wine glass that dies away fast), a choir when the course is finished, one note of the choir
  on a bhop, and a crow caw on orb pickup. The GA sound follows the GA bar: it swells while the bar fills
  and blooms into a steady chord when it is full. When GA ends without a launch it trails off, sinking in
  pitch. A slingshot or superjump ends it upwards with a burst of the choir, a bigger and brighter one at
  full charge.

---

## 12. Multiplayer-ready architecture (single player now)

Build single player only, but avoid decisions that would make multiplayer a rewrite. The original game's
multiplayer is several players running the same course in parallel without interacting, so the first
multiplayer version should do the same: each player simulates their own movement, other players appear as
ghosts, and runs can be validated by replaying inputs. No player-to-player collision.

- **Pure sim step:** `step(state, inputs, dt) -> state`, with no reads from the renderer, DOM, wall clock or
  globals. Camera, effects, audio and UI read state but never change it. Randomness, if any, comes from a
  seeded generator stored in the state.
- **Inputs as timestamped commands:** the sim consumes an input log, not key states. A run is
  `(level id, sim rate, input log)`. This is the same format as the acceptance tests, so replays, ghosts,
  speedrun verification and tests share one mechanism.
- **Serialisable per-player state:** one `PlayerState` holds everything that changes (position, velocity,
  GA state, charge, cooldown, collected orbs, current checkpoint, run timer). Keep it as
  `players: [PlayerState]` even with one player.
- **Immutable shared level:** moving elements (if any) are functions of run time, not mutable objects.
- **Time is the sim tick count:** the run timer is `ticks / sim_rate`.
- **Determinism where practical:** fixed sim rate, fixed update order, and no transcendental maths
  functions whose results can differ between engines, so replays reproduce the same run.

Deferred: networking, lobbies, ghost interpolation, server-side replay verification, and using other
players as GA targets (a gameplay change that needs its own design, since in the real game GA targets allies).

---

## 13. Build order

1. Level records that generate both mesh and collider; controller, tick order, crouch, landing
   jump; sim as a pure step with an input log.
2. GA flight, targeting, charge, hold/release, end window.
3. Cancel GA and event ordering.
4. Collision response against exact geometry.
5. Beam and latch rules.
6. Calibration pass; tune until the Y and L rows pass. Play it before building more.
7. Checkpoints, levels, a reachability checker, replays.
8. Designed extras (D rows), then optional S rows.
9. Multiplayer, on top of the existing input-log format.

Overwatch assets, names and Mercy's likeness belong to Blizzard. Build your own character, art and names,
and copy only the mechanics.

---

## 14. Technical implementation

The game is a web wasm based game written in Haskell using the miso library.
When writing it, look for opportunities where you can use existing libraries to write less code.
