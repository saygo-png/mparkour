# Mercy Parkour: Rules-First Design Spec

## Background: what Mercy parkour is

Mercy parkour is a community-made game type from Overwatch: obstacle courses crossed with Mercy's movement kit,
mainly her GA dash.

- A course is a series of checkpoints on flat ground. Standing on the ground anywhere except inside the
  current or next checkpoint circle returns you to the last checkpoint, and so do kill zones.
- GA locks onto a target and flies you to it. In parkour the target is a "crystal" that moves to the next spot
  on the course as you progress.
- The skill is chaining techniques around GA (slingshot, superjump, bunnyhop, propjump and dozens more).
- Each section between checkpoints allows a limited number of GAs, usually one. Refresh orbs give one back, and
  some orbs must be collected before the next checkpoint counts.

This project recreates that as a standalone, first-person 3D game with the same movement rules.

---

## 1. Design targets

- **Web browser.** Runs on ordinary hardware without installation.
- **High framerate over fidelity.** Aim for 144+ fps (6.9 ms per frame; 240 fps is 4.2 ms). Tech timings
  are tight, so smoothness and input response come before visual detail.
- **Low-fidelity graphics.** Flat or simply lit low-poly geometry, few materials, no post-processing, no
  real-time shadows. Crystals, orbs, checkpoints and kill zones must be instantly recognisable.
- **What you see is what you collide with** (section 4).
- **Multiplayer by ghosts** (section 12).

Budgets on a mid-range laptop: under 0.1 ms per sim tick, 4 ms and 100 draw calls per frame, and no needless
allocations in either.

---

## 2. Principle and terminology

Do not implement techs. Implement a small set of movement rules and treat every tech as a test the rules
must pass. If a tech fails, a rule is wrong or missing. Fix the rule, never add `if tech == X`.

Tech names follow mercyparkour.codes/tech. Tags:
- [SITE] = stated on a tech page. [USER] = from the project owner's knowledge of the game, or their decision.
  [measured] = from Workshop logs of Overwatch (section 9). [HYP] = a hypothesis, to verify by measurement.
  Unmarked = our design or a published figure.

Definitions [SITE]:
- Slingshot (sling): press JUMP while in GA. You launch along the direction you are looking.
- Superjump (sj): press CROUCH while in GA. You launch upward.
- Cancel GA: release the GA key.
- Cancel sling, cancel sj: release the GA key, then press JUMP or CROUCH right after it.
- Glide: hold jump in the air to slow your fall.

Default inputs (all rebindable): GA = left Shift (hold to fly, release to cancel), jump/glide = Space, tap
jump = right click (a jump held for one tick, however long the key is), crouch = C or [, beam = left click,
move = WASD, look = mouse, R = back to the last checkpoint, F+E or left Shift+F+E = restart the whole run, F+left click
or C+F+left click = skip to the previous checkpoint, F+right click or C+F+right click = skip to the next one, T = show
or hide the fastest way, Y = another way. [USER]
Ctrl is avoided because it collides with browser shortcuts such as Ctrl+W. [USER]
A setting makes GA a toggle: one press starts or buffers it, the next cancels it. When GA
ends, also with a launch, the toggle is off again, and the launch goes as far as with GA held, until a bhop, which
needs GA let go (5.2). It is the default on phones. [USER]

---

## 3. Constants

All of them are in `src/Mparkour/Config.hs`, with what they mean and which are measured. The capsule's size is
[HYP], and the wall restitution and its threshold are guesses (section 9).

---

## 4. Physics basics

- 3D kinematic capsule, collide-and-slide against 3D geometry, in sub-steps so that nothing fast tunnels.
- **Fixed-timestep sim, decoupled from rendering.** The sim runs at Overwatch's tick rate, 62.5 Hz [measured].
  Rendering interpolates between the last two sim states.
- **Timing windows are in milliseconds**, so feel is identical at any display rate.
- **Collision response** keeps the tangent velocity and reflects a fraction of the normal velocity when the
  normal speed is above a threshold (otherwise zeroes it). Capsule contacts with corners and edges give
  slanted normals, so bounces go up and sideways without extra rules.
  Ground contacts are the exception: they push straight up and only remove vertical velocity, so standing
  still on an edge or a slope never slides you.
- **Falling and gliding:** going up, only gravity acts. Going down, a drag grows with the square of the speed:
  the acceleration is `-g * (1 - (v / top)^2)`, where `top` is 30 m/s, or 2 m/s while jump is held (the glide).
  In one tick the drag takes no more than the whole speed of the player, sideways included. Pressing jump in a
  fast fall can so throw the player up a little. Horizontal motion is unaffected. [measured]
- **Air control:** the movement keys accelerate the player toward `wish * fastest`, where `fastest` is the run
  speed or the current speed, whichever is higher. When the wish is less than 90 degrees from the velocity, that
  only sets the direction: the speed goes up by the full acceleration, up to `fastest`. In sharper turns the
  player slows down. Before that, speed above the run speed drains by 1.925/s of what is above it. [measured]
- **On the ground** friction slows the player down first, then the keys accelerate them, both at a constant rate.
  The keys speed the player up to the run speed. Above 6.2 m/s the friction grows with the speed. [measured]
- **Movement grid:** how far the player moves in a tick is rounded to 1/1024 m along each axis. [measured]
- **Landing:** the ground catches a falling player from 1.6 cm above it. [measured]

### Exact colliders

Techs such as Roll, Wall Bounce, propjump and Stuck depend on exactly where an edge or corner is.

- **One source of truth.** The renderer and the physics both use the same record of each solid, with no padding
  or simplification.
- **Primitives.** Solids are convex polyhedra. A free-form triangle mesh is allowed only if the collider uses
  those exact triangles.
- **Crystals have no collision.** They are GA targets only: the player, GA flight and launches pass through
  them, and they don't block line of sight. [USER]
- **No decoration in reach.** Scenery that is not solid must be out of reach.
- **Trigger volumes are what they look like**: a checkpoint's circle, an orb's sphere, a kill zone's volume.
- **Line of sight uses the same geometry.** What blocks your view blocks GA.
- **The player's collider is the capsule.** Any visible player model is drawn as or inside it.

---

## 5. Tick order (part of the ruleset)

1. Resolve the input events in the order of their own (sub-frame) timestamps.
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
- While GA pulls, the feet are pulled up 0.25 m, and by the rest of a crouch in progress. The body can sink that
  deep into the ground, and comes back up when GA stops pulling. [measured]
- That one rule gives:
  - Crouch GA: crouch and GA nearly together. The body keeps sinking, so the flight is pressed onto the ground
    and passes under things like doorframes. GA steers ever more steeply up at its stop, so it ends in a hop.
  - GA from a settled crouch: the height no longer moves, so it flies like a plain GA.
  - Reverse crouch GA: stand up and GA nearly together. The flight is lifted, then comes down steeply.
- A pulling GA keeps the stance it started in, so the camera stays low for the whole crouch GA. [USER]

### 5.2 Landing jump (bunnyhop)

- One stored bhop. Standing on the ground stores it. A jump from the ground uses it up, so a
  ground jump never gives a bhop. Walking off a ledge, a GA from the ground, a sling or a cancel all keep
  it. [USER] A launch that starts below the ground (5.1) neither stores one nor counts as a landing. [measured]
- On the landing tick, if a bhop is stored and jump is held, jump immediately, skip friction and use it.
  Horizontal speed carries over, and the landing does not kill. [SITE]
- The next landing with jump still held is a normal one (a death on kill ground). A landing during GA flight
  never bhops; a landing in its end window does, and the window goes on. During the boost after a launch
  (6.3), a landing only bhops once the GA key is let go. [measured]
- Regen Bhop: a launch at the end of a GA, with the feet on the ground, stores the bhop again in two cases: a cancel
  superjump (6.3), or a slingshot with jump held for only one tick. Touching the ground while GA or its launch window
  lasts doesn't store one, and neither does a normal slingshot or superjump. Slippery surfaces never store one. [USER]

---

## 6. GA

### 6.1 Flight

- Start: GA key down, valid target, cooldown ready, and a GA left in this section (10). Latch the target.
- GA buffer: while the GA key stays held, GA starts on the first tick a target is under the crosshair and
  the cooldown allows it. Releasing the key or respawning drops the buffered GA. [USER]
- While GA pulls, it steers toward the target with high acceleration. The direction ignores the camera and the
  movement keys. [USER, measured] The player's velocity to the side of the flight fades out over the first
  0.2 s. [measured]
- End window: once GA stops pulling, the player falls and keeps about 7 m/s, with GA still active. This is the
  dip that late slingshot and late superjump exploit. [SITE] The movement keys turn the flight relative to the
  camera with the normal air control, so holding forward and looking to the side bends the end of a GA. It
  bends only sideways, never up or down. With no movement key held the camera does nothing. [USER, measured]
- GA flies to a fixed point and steers at it from wherever it is. For a target on the player's level that point
  is 3.7 m short of the target and 0.5 m higher than the player. Every metre of height between them brings it
  0.5 m closer, until it is right at the target. Every metre that the player starts above the target raises it
  by 0.1 m. [measured from 20 m below to 16 m above]
- The speed falls from 17 m/s to the arrival speed over the last 4 m, in proportion to the distance left. The
  arrival speed is the current speed with its horizontal part held to 7 m/s and its vertical part to 5 m/s, and
  at most 8 m/s: 7 for a level GA, 8 for one that climbs at 45 degrees, 5 straight up. [measured]
- Arrival: once GA has gone past that point it stops pulling, and a tick holds the velocity to 7 m/s
  horizontally and 5 m/s vertically. The end window follows. A crouch GA ends going up, so its hop peaks near
  1.2 m. [measured]
- GA also arrives when a solid, such as a roof right above the target, holds the player less than 2.8 m from that
  point. [HYP]
- The end window lasts 0.35 s, also when the player lands before that. Launches work until it is over,
  also from the ground. [measured]
- GA ends on key release, at the end of that window, or on a launch action. The cooldown starts when
  it ends, or after a launch when the boost ends (6.3). [measured]
- GA works on targets from 4 m away, whose body (6.4) is within 30 m. The point it flies to can be behind the
  player. [measured]
- If an obstacle blocks the flight farther from that point, the player stays in GA pushing against it.

### 6.2 Charge

- Charge rises while GA is active, also against an obstacle (propjump). A fuller bar launches higher and
  farther. [SITE] It starts to grow 27 ms into GA and is full a second later. [measured]

### 6.3 Actions during GA

- Jump (slingshot): the velocity becomes `normalize(look + lift * up) * speed`, using the look direction at the
  press. `lift` goes from 0.5 to 0.6 with the charge. `speed` goes from 11 to 17 m/s with the charge. Looking up or
  down adds up to 20% to it, in proportion to the charge and to the pitch (89 degrees counts as straight up). [measured]
- Crouch (superjump): the same as a slingshot that looks straight up. [measured]
- Gravity, drag and the keys act from the tick after the launch. Jump held then glides, so a slingshot straight
  down only falls fast when jump is let go at once, as a turn of the wheel does. [measured]
- Both start a boost of 0.99 s. Until it ends, holding GA keeps the air drain away (section 4). Releasing GA
  lets it act and cuts nothing off, and pressing GA again doesn't stop it. [measured]
- GA held through a launch starts the next GA as soon as the cooldown is over and a target is faced (6.1).
  [measured]
- A slingshot with the back key held, and not the forward key, goes exactly opposite to the look, at 80% of the
  speed: looking down launches up. The keys don't change a superjump. [SITE]
- Releasing GA with no action (Cancel GA): end GA, keep the velocity, start cooldown.
- A launch within 3 ticks after releasing GA still works, with the charge from then. It keeps half of its speed over
  the ground and all of its upward speed, so a cancel sling is short and a cancel superjump as high as a normal one.
  With GA let go, its landing can bhop at once. Until the 3 ticks are over the ground is as safe as during a GA, so a
  cancel superjump late in the dip can touch it and so regain the bhop (5.2). [USER; the window and the half are HYP]

### 6.4 Targeting and beam

- Valid target: anchor in range with line of sight, always ranked as Overwatch's "GA Target Priority"
  setting does with Prefer Facing: the faced crystal, or else the beamed one. [USER]
- The player faces a target while looking at most 12 degrees beside its body: an upright capsule of 2 m with a
  radius of 0.5 m, so close targets are easier to face. That is Overwatch with a GA sensitivity of 80%. [measured]
  The beam uses the same angle. [HYP]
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
| Backwards Slingshot | the back key turns the slingshot around (6.3) | Y |
| Late Slingshot / Superjump | end window and charge peak (6.1) | L |
| Cancel GA Slingshot / Superjump | launches right after releasing GA (6.3) | L |
| Bunnyhop, GA Cancel Bhop | landing jump (5.2) | Y |
| Pseudo Bunnyhop, Regen Bhop | sling velocity into a landing jump; a cancel superjump or one-tick slingshot off the ground in the dip stores the bhop again (5.2) | Y |
| Crouch GA (bhop / sling / sj), Walking Slant Jump, Reverse Crouch GA | motion of the crouch carried into GA (5.1) | Y |
| Propjump, Beamless Propjump | beam/latch + blocked flight + charge over time | L |
| Instant Superjump | very short GA that keeps its speed when released, target above | L / D |
| Wall Bounce, Roll | collision response against exact edges and corners | L, Y |
| Cloud Jump / Bounce | bounce volume | D |
| Stuck / Balances | collision edge case + launch timer | D or S |
| Ghost GA, Sit Emote | stale target latch; emote state leaking into grounded flag | S |
| Superjump Rez, Sling Rez | adds a rez interaction | S |

Only D and S rows get explicit mechanics, and only deliberately.

### 7.1 All techs and what they are built from [USER]

SJ = superjump, sling = slingshot, bhop = bunnyhop. A tech without anything it is built from is a mechanic of its own.

| Tech | Built from | What it is |
|---|---|---|
| GA | | The dash to a target |
| Glide | | Holding jump in the air falls slowly |
| Bhop | | A jump on landing |
| Orbs, Kill Orbs | | Orbs that have to be picked up, and orbs that kill |
| Refresh Orb | GA | An orb that gives a GA back |
| Sit Emote | | At its end the character gains height without starting from the ground, for a longer glide and bhop |
| Flying Sit Emote | | Started on the ground and carried off a ledge: the player floats down and gets the gain in height in the air |
| Balance | | Standing still for 3 s on a slippery surface with the keys and the geometry, which launches the player up |
| Stuck | | A spot on a slippery surface where the player can't move, or hardly, which gives the same launch |
| GA Cancel | GA | A GA that ends without a sling or SJ |
| End of GA Bend | GA | A short time at the end of GA in which the player can move a bit |
| Crouch GA | GA | Crouch, then GA fast: the GA goes lower and an SJ higher |
| Reverse Crouch GA | GA | GA while standing up: the GA goes higher |
| Crouchless Crouch GA | GA | Jump, and GA just before landing: like a crouch GA without the crouch |
| Sling | GA | A launch along the look |
| Crouch GA Sling | Crouch GA, Sling | A sling out of a crouch GA |
| Backwards Sling | Sling | A sling with the back key while looking forward |
| Tapered Sling | Sling | GA stays held to keep the speed, and short glides change the path |
| Cancel Sling | Sling | Cancel GA and sling right after: much slower than a sling with the same charge |
| Slingdown | Sling | A jump of one tick while looking far down. A longer one doesn't go down as steeply |
| SJ | GA | A launch upward |
| Crouch SJ | Crouch GA, SJ | An SJ out of a crouch GA |
| Cancel SJ | SJ | Like a cancel sling, but hardly lower than an SJ. Late in the dip, where the feet touch the ground, it regains the bhop |
| Instant SJ | SJ | With a beamed target above, fall along a wall and tap GA: goes far up without charge |
| High Velocity Bhop | Bhop, GA | A bhop at high speed, often out of a slingdown |
| Regen Bhop | Bhop, SJ or Sling | Getting the bhop back without dying, with a wheeled sling or a cancel SJ |
| Wheeled Sling Regen Bhop | Sling, Regen Bhop | A sling with a jump of one tick while the dip at the end of GA touches the ground |
| Propjump | GA | GA to a beamed target from behind geometry, to get stuck there on purpose and charge in place |
| Beamless Propjump | GA | The same without a beam, where the player gets stuck anyway, often with a crouch GA or reverse crouch GA |
| Walking Slant Jump | GA | Walking down a slight slope bumps the player down. GA in that moment goes lower |
| Reverse Walking Slant Jump | GA | The same, but the GA curves up, more than a reverse crouch GA |
| Reverse Slant Jump | GA | The same bump from jumping onto some surfaces, to curve GA up |
| Roll | GA | Bouncing off the geometry at high speed |

The game has no emotes. Crouchless crouch GA and the slant jumps come out of the rules, but much weaker than described.

---

## 8. Acceptance tests

`test/Acceptance.hs`. A test is a tiny scene, a timestamped input script and an expected outcome class, for
every tech that works and every rule that was once wrong. Run all of them whenever a constant changes. Scripts
use the same input format as run replays (section 12).

---

## 9. Calibration against Overwatch

Use Workshop logging (position, velocity, camera direction per tick) on an empty map. Fit constants and pick
between hypotheses; do not copy trajectories. Record the game version with the data.

Still open:
- Whether a blocked GA charges like a flying one.
- How fast cancelled launches are, and how long after releasing GA they work.
- Slingshots into walls at several angles: restitution and threshold.

---

## 10. Checkpoints and levels

- Surfaces come in two kinds. [USER]
  - Ground: the floor and most obstacles (walls, pillars, roofs). Standing on Ground outside the current or
    next checkpoint circle returns you to the last checkpoint, also on top of a wall. Touching it from the
    side is safe. Old, completed checkpoints count as ground.
  - Slippery: holds you up but never returns you. You stay in the air state on it: no friction, no jump,
    bhop or crouch, so any sideways speed carries you off and balancing on it is hard. While you slide on
    it, the movement keys accelerate you by only 2.75 m/s2, a seventh of the air control. Slippery slopes
    never bounce you. [measured] Standing still on it for 3 seconds bumps you straight up, as high as a
    jump. [USER]

  Touching Ground while a GA is active (flight or coast), or can still launch (6.3), never returns you. Only standing
  on it after that does. Checkpoints and required orbs work as usual. [USER]
  Kill zones also return you, anywhere. They are see-through, and never add up where they overlap. [USER]
- Checkpoint: a flat circle on the ground, radius per checkpoint (2.8 m on the main course). It counts only
  when you land on the ground inside it, not while passing above it, and not on a roof over it or under its
  platform. It is drawn as the circle plus a short cylinder wall whose colour fades upward to 10% opacity. [USER]
- Checkpoint colours: the next one is green and the one after it aqua. The current and the completed ones are
  gray, and of those only the current one has its wall. Any further ones are hidden, and so are the
  crystals and orbs of the sections that lead to them. The rim (the cylinder wall)
  of the next one shows faintly through what is in front of it, so players know where to land. [USER]
- Reaching a checkpoint resets the GA cooldown at once. A GA still active then ends without a cooldown. [USER]
- GA limit per section: each checkpoint sets how many GAs the section after it allows: a number (1 by
  default, which about 95% of levels use) or unlimited. Respawning refills it. [USER]
- One crystal per player, the only GA target. The level lists the places it can be, each with the checkpoint
  and the number of refresh orbs picked up since that bring it there. It moves when the player reaches a
  checkpoint or picks up a refresh orb, stays where it is if no place matches, and goes back when a respawn
  puts the orbs back. An attached beam stays on it when it moves (range and line of sight then count from the
  new place, but the move doesn't restart the 1.5 s timer, 6.4). A GA in progress keeps flying to the place it
  targeted. The other places are drawn as gray crystals (unless hidden, see above) and can't be targeted or beamed. [USER]
- Refresh orbs give one GA use back. The cooldown goes on as without them, so the next GA waits for it. [USER]
- Required orbs must be collected before the next checkpoint counts: landing in it without them resets you, and the
  top half of the screen says "Pick up the orb. 0/1" (collected / needed) for 3 s. [USER]
- Only the orbs of the section that starts at the current checkpoint are active: coloured, and possible to pick up. The
  others are the gray of the inactive crystals (unless hidden, see above). [USER]
- Free mode: after the last checkpoint, the ground no longer returns you, deaths stop counting and GA is
  unlimited until the run is restarted. All crystals are active: yellow, and usable for GA and beam. So
  are all orbs. [USER]
- Skipping goes to the checkpoint before or after the current one, with everything as after a respawn. The run
  then stands still: its timer is paused, and the checkpoint the player skipped from is remembered. They can play on
  from anywhere, also to the end, but neither the time nor the deaths count and the map isn't completed. The run goes
  on once they are back at the checkpoint they skipped from, by skipping or by playing. Until then the wand is gray,
  but not its leaf, and the HUD shows that checkpoint in brackets: "Checkpoint 5 (2) / 8". Infinite mode has no skipping. [USER]
- Respawn is instant, with GA state, charge and cooldown reset.

### 10.1 Infinite mode

- A course of random sections without an end. The score is the number of checkpoints reached; the best one is
  remembered. [USER]
- Any reset (death or the reset key) ends the run. The next one starts at once, on a new course. [USER] Players
  who reset faster than the game can make courses start on the same one again.
- It is an easy mode to chill and fly around in smooth movement. Its sections only need slingshots [USER], never
  backwards ones. Its difficulty goes from 1 toward 3, two thirds of the way by the 16th section.
- It is a procedural map (10.2) without an end, which the game makes while the player runs. [USER]
- While the player runs, the starts of the next five courses are made ahead, up to where the rest is in the fog. The
  Procedural page does the same, a few milliseconds per frame, so that Play starts at once. Other pages of the menu
  make nothing ahead, so that it isn't slow. [USER] If Play comes before a start is there, a loading screen shows the work.
- A course is made up to 20 sections ahead of the players, so nothing appears in view. [USER] All that work fits in
  between the frames, a few milliseconds at a time.

### 10.2 Procedural maps

- The player sets what a map should be like, and the game makes it: the number of checkpoints, the difficulty of the
  first and the last section, how much there is of turns, heights and obstacles, and which techs the ways through it
  may need (slingshot, slingdown, superjump, cancel, crouch GA, reverse crouch GA, bhop). [USER] The same options and
  seed always make the same map. They are remembered.
- The map is made once the player clicks Play. Until it is there, a loading screen shows how many of its checkpoints
  are made, with a bar that moves smoothly. It stays until the map is drawn. It keeps the menu's
  background, without a flash in between. [USER] The mouse stays free, and the work goes on in the background. A Cancel
  button goes back to the options, and Escape does nothing. [USER] Then a click starts the run.
- It plays like any other map: a reset or a restart keeps it. [USER]
- Difficulty is only about precise inputs, and about finding out how to get from one checkpoint to the next. It is
  never about how far something is. [USER]
- Sections need different techs of 7.1. [USER] The generator picks how a section starts, how the player leaves GA,
  and whether there is a bhop, and builds the section around that. It picks what is the least like the sections before.
  - Starts: GA, crouch GA, reverse crouch GA, or a jump off the checkpoint for an orb. That jump uses the bhop, and
    a one-tick slingshot off the ground at the end of GA gives it back. [USER]
  - Ways out of GA: slingshot, backwards slingshot, slingdown, superjump, or a cancel.
  - No section needs a cancelled slingshot, since its numbers aren't measured in Overwatch yet. [USER]
- Gates make inputs count. A gate is a red bar to go over or under, with an orb in it that the player needs. The orb
  sticks out only as far as the height may be off, down to about 20 cm. One is across the flight. Another one is across
  GA, where only one kind of GA gets through. At the lowest difficulties there are nearly none.
- Around the flights are random walls, towers, V-shaped wings, deep blocks or beams. A map goes up and down, and not
  every section has a tight roof. [USER]
- Sections are over fast, so that maps are snappy and good to speedrun [USER]: a way takes at most about 2.7 s from
  the start of its GA, and a jump for an orb about 0.7 s before that.
- Difficulty is the margin of error: the smaller it is, the harder the section. [USER] The way that a section is made
  around works at about 17 ticks in a row at most at difficulty 1, at 7 at 10, and at 1 from 18 on. The aim, the
  checkpoints and the gaps shrink with it.
- The difficulty sliders say what their number means: how many milliseconds too early or too late a launch may be, and
  how wide the checkpoint is. [USER]
- A player who does something else has it no easier. [USER] Every section is tried with other kinds of GA and launches
  that aim at the last orb. It is thrown away if one of them works for much longer than the way should, with room to aim.
- Some options leave little that works, so the time for a launch grows with the tries for a section.
- Long glides are no fun, so the ways only have short ones [USER]: at most a second at difficulty 1, and less in harder sections.
- The generator has no rules or constants of its own: everything is played in the sim, so a change of a constant (3)
  changes the maps too. [USER]

### 10.3 The ways through a section

- On request the game lists the ways to the next checkpoint, the fastest first, each kind once. [USER] It knows a
  slingshot, slingdown, superjump or cancel out of a normal, crouch or reverse crouch GA, a glide of any length, and a bhop
  on the way. A slingdown is a slingshot that looks far down. Its jump is held for one tick only, so that the player goes
  down without a glide. [USER]
- It tries launches in the sim, from the middle of the checkpoint and straight to the next, and only lists what gets there.
  There may be faster ways that it doesn't know.
- When the player tries the way shown and dies or goes back to the checkpoint, the game says what was the most off, such
  as "SJ 2 ms early". [USER] It compares where GA started, the crouch, the launch, the aim and each key after it. Each
  difference is played alone in the sim, with the rest as in the way. The worst is the one that ends the furthest from
  where the way does, first of those that miss the checkpoint. If the way still works with all of them, it was the steering
  in the air.
- A procedural section is made around a way, so there the game shows that one at once and searches for nothing. [USER]

---

## 11. Web implementation notes

- Input: pointer lock with raw (unadjusted) mouse movement, because slingshot direction depends on the look
  direction. Take timestamps from the input events.
- Window: on a PC the game plays in the browser's window. The browser's own fullscreen (F11) works and stays
  on through pausing and the settings. [USER]
- Touch: phones play too, simply: an on-screen joystick and buttons, dragging to look, no pointer lock, in
  fullscreen where the browser has it. A PC never creates the touch buttons. [USER]

### 11.1 Presentation [USER]

- Menu: clean and minimal, without a title, or outlines but for the maps' pictures. Its buttons
  (play, procedural, multiplayer, controls and settings)
  stay in a column beside the page they open, and nothing moves or changes size when a page shows something else.
  Until the player picks a map, only the rain is behind it. [USER]
  It fills every window the same way, in the font that comes with the game. Its text can be selected. [USER]
  Problems show in red below its buttons, such as a browser that blocks storage, so that nothing is saved. [USER]
- Procedural: one page starts infinite mode, and has the sliders and options for a procedural map. [USER]
- Loading: the page is very fast to load. [USER] The menu appears first. The maps load after it, and the
  scene, but for the rain and the maps' previews, is made when the player picks the first map.
- Controls: one page lists every action with its keys, and changes them. [USER] Every action takes
  any number of bindings, each a key, a mouse button, or several held together. Mouse sensitivity and toggling GA
  are there too. The controls and the settings each have a button that resets that page to its defaults. [USER]
- Settings: the FOV (in degrees across a 16:9 window as in Overwatch, 103 by default [USER]), volume, frame timing,
  rain (on by default), racing the best run (on by default) and the colorscheme.
- Maps: the menu opens on the map selection [USER], a grid that has room for many maps. Each
  shows a live preview of its start, over which the camera sways slowly (and stops while the preview is hidden), with a
  thin square border a little stronger than the grid's lines [USER], its title, difficulty and whether it has been completed. Clicking
  a map plays it. The tutorial is always the first one, then the easiest. [USER] Beside the maps are the
  description, the best time and a small graph of the times of the latest completed runs of one of them, which
  its Details button picks. Hovering over a run in the graph shows its time and date. [USER]
  An upright phone shows only the maps, and Details puts these in place of the map's picture.
  All this shows with the menu, and the logo's diamond turns in place of a preview until it is drawn. [USER]
  The difficulties are those of https://mercyparkour.codes/extras.
- Racing the best run: a ghost as in section 12 plays the inputs of the player's best run on the map. It keeps to the
  run's timer: it starts again when the timer does, and waits while a run is paused by a skip. It is optional. [USER]
  When the map or the rules have changed so much that it never finishes, the next completed run replaces it.
- Logo: the favicons are made from `web/logo.svg` when the site is built. A link to the game on social media,
  Discord above all, shows a short clip of the game in a low strip, `web/link-preview.webp`: it is there to impress
  people, so that they try the game. [USER] On Discord it also has a Play button, which opens the
  tutorial instead of the menu. [USER] The first click then starts it, as browsers only lock the pointer after one.
- Look: a grid of thin lines on the ground, one every 2 m [USER], all in the colours of one colorscheme.
  There is no lighting: floors, walls, the wand
  and its leaf each have one flat colour, and walls are darker than floors. The tops of slippery
  surfaces are brighter than their sides. [USER] Everforest is the default; gruvbox dark,
  gruvbox light and monokai come with the game, and players can add their own in the settings.
  The wand is each scheme's closest colour to brown: the light orange in gruvbox.
  The grid is fainter on walls. [USER]
  Stars have the colour of faint text, and their own entry in the schemes, so that players can change it. [USER]
- HUD: a vertical GA meter to the right of the crosshair, with an ∞ symbol while GA is unlimited. It is empty
  when no GA is left. A finish banner shows the time and that free mode is on.
  The fps change once a second, to be readable: the average of that second. [USER]
- The fastest way: on request (a key or a setting), a thin line shows the predicted flight (10.3) to
  the next checkpoint: yellow while GA pulls, orange from the launch on, green after a bhop. The top left lists the
  techs and the time of every way found, and when to launch, and below them what was the most off in the last try. A key switches to another way. [USER]
  The line is see-through, but never adds up where it overlaps itself: only its nearest part shows. It fades out near the
  camera, so that it doesn't block the view. [USER]
- Viewmodel: a branchy wooden wand coming from the bottom-right corner. The GA beam is
  thick and comes from the wand tip.
- Target hover: the crystal under the crosshair gets a soft glow around it (a halo
  behind it: vertically stretched from the side, round from right above or below). While a crystal is
  targeted, the crooked wand's tip points straight at it: a ray out of the tip hits the crystal. When a GA
  starts, the wand and the crystal wiggle in sync: the crystal rocks as seen by the player, the same from every
  direction, and spins half a turn. Its centre stays in place, so it always shows where the GA is going.
- Dissolves: orbs, crystals and checkpoints fade out while they grow when they go, and shrink into place when
  they come (0.45 s, crystals 0.35 s, checkpoints 0.3 s). A reached checkpoint sends two waves of
  light out over the ground, a green one and a gray one, 0.6 s in all. Its green turns gray as the
  first passes. Only the look takes time: the rules change at once. Kill zones stay visible through what fades. [USER]
- Bhop: a green leaf on the wand shows that a bhop is stored. It grows from root to tip when one is stored on
  the ground, and with a regen bhop it is there at once, oversized, and quickly shrinks to its size. [USER] It
  leans and swings as the player flies, and falls off when the bhop is used (also by a jump from the ground). A
  landing jump sends a wave of the same green out over the ground from under the player's feet, which keeps up
  with them, and the wand casts it: it strikes down and swings back.
- Rain: thin streaks fall straight down around the player. Each lands on the highest surface below it with a
  small ripple and a few droplets that jump up, so it is dry under roofs. It swells and
  calms down slowly by itself. It is a neutral light tone, never blue. Only a look, and meant to be calming. [USER]
- Wand sway: the wand is heavy and held in a hand. It lags a little when the player speeds up, stops, lands or
  turns, and settles slowly without swinging.
- Sounds, a serene soundscape. Every sound is part of a bigger piece that the player composes live. [USER] GA,
  launches, bhops, orbs, footsteps and deaths are notes of one choir, in the key of the glide, A flat major. The
  song has a few chords that go round: while the GA bar fills, the notes of a chord that wants to go on join in
  one by one, and the launch takes them to the next chord, longer and louder at full charge. Without a launch,
  the notes die away and the song stays where it is. The other sounds play notes of the current chord: a bhop
  springs up to one, an orb runs up three high ones, footsteps are the bass, and at a death the low notes sink
  away. Footsteps are deep, smooth and very quiet [USER], with a soft breath of air and without impact. The
  glide is a calm choir in the background [USER] that loops and pauses between glides. It is heard as soon as
  jump is held in a fall [USER], and opens with every launch, so that a launch with jump held is one sound
  [USER]. A checkpoint is the clink of a wine glass with a soft echo that dies away fast, on A flat, which all
  the chords have. A choir sings when the course is finished.

---

## 12. Multiplayer

Several players run the same course in parallel without interacting, as in the original game. The others appear as
ghosts without collision, with their name, their wand moving as they see it, its leaf and beam, and they crouch.
The wand is gray for the others too after a skip. A ghost fades out from 2 m to 0.5 m away. [USER]

- **Private rooms:** whoever has a room's link can join, and nobody else can, or see the players' IP addresses. [USER]
  The link holds a random secret of 122 bits, which browsers never send to a web server. Making or leaving a room
  loads the page again.
- **No server of our own:** the browsers connect directly (WebRTC, with the library trystero). They find each other
  through public relays, which only see hashes of the secret and what is encrypted with it.
- **TURN when a direct connection fails:** a free server of Metered then passes on what the players send, encrypted.
  Players don't have to set anything up for it, and it must never bill us. [USER]
- **Players send their inputs**, and everyone else plays those in their own sim. So changed physics only show on the
  cheater's own screen. [USER] Their latest state goes along when someone joins and every few seconds, and only who
  doesn't play the run yet uses it, to start from there. If their versions of the game differ, both are told to reload
  the page.
- **Every course can be shared:** maps, procedural maps and infinite mode. [USER] A run says where its course comes from
  (a file or a procedural map's options), and Join on the Multiplayer page starts the same. For a procedural map it also
  says which of the generator's tries worked, so that the others have it nearly at once. [USER]
- The HUD and the Multiplayer page list the players and where they are. Players pick their names. [USER]

- **Pure sim step** with no reads from the renderer, DOM, wall clock or globals. Camera, effects, audio and UI
  read state but never change it. Randomness comes from a seeded generator in the state.
- **Inputs as timestamped commands:** the sim consumes an input log, not key states. Replays, ghosts, speedrun
  verification and tests share that one format.
- **Per-player state:** one `PlayerState` holds everything about a player that changes, so that ghosts are players
  like any other.
- **Immutable shared level:** moving elements (if any) are functions of run time.
- **Time is the sim tick count.**
- **Determinism where practical:** the same log replays the same run.

Deferred: server-side replay verification, and using other
players as GA targets (a gameplay change that needs its own design).

---

## 13. Technical implementation

The game is a web wasm based game written in Haskell using the miso library.
When writing it, look for opportunities where you can use existing libraries to write less code.
Its Prelude is relude, used the way relude means it: `Text`, not `String`, and no partial functions (no `Relude.Unsafe`). [USER]

Every line of code is a liability. `app` and `src` have at most 5000 lines, as `tokei` counts them
(without comments and blank lines), and lines of at most 180 characters, but for calls of JS. The `size` check fails
past that. The point is code that is easy to understand and maintain: reuse and abstractions make room, not dense
lines. [USER]

Overwatch assets, names and Mercy's likeness belong to Blizzard. Build your own character, art and names,
and copy only the mechanics.
