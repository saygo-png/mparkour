// Whether a player who steers could get through a section, on so many ticks in a row.
//
// A steered flight goes up and down like any other. Over the ground it can be anywhere that its speed
// gets it to by then, if no solid is in the way. Steering costs no time here, so this finds all that a
// player can do, and a bit more.
//
// An area over the ground is a bitmap, with a row of cells in a vector. Most launches don't even work on
// a coarse map. The others are looked at again on a finer one.
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

enum { TICKS = 1024, PULL = 7, LAUNCH = 3 };

// A fall from a peak by the tick: how far, how fast, how far when gliding, and how far over the ground a
// player gets who is faster than running by 1 m/s. Then how long a fall takes, by the root of its height
// in 1/64.
typedef struct { float fall[TICKS], speed[TICKS], glide[TICKS], drain[TICKS], falling[TICKS]; } Tables;

// The numbers that Mparkour.Steer gives.
typedef struct {
  float gravity, tick, jump, run, accel, boost, body;
  // The body is round: an edge that is so far beside its middle still carries it, and lifts it so far.
  float edge, lift;
  // How fast a glide goes down, how much later than if it did from the start, and how long a fall is as fast.
  float sinking, lag, gliding;
  float fastest;  // launch or GA
  float window, launches, charged, target, x, z, radius, solids, grounds, left, back, size;
} World;

typedef struct { Tables t; World w; float *grounds; } Scene;

// How far a steered flight has to stay away from solids and from the checkpoint's edge, so that
// it doesn't have to be exact.
static const float SPARE = 0.05f;
static const float FAR = 1e6f, NEAR = 0.03f;
// So many ticks pass between two areas. A glide can end at each.
enum { STEP = 4 };
// The heights, in metres, and the speeds, up to the fastest, that ends of glides are looked at for.
#define BAND 0.1f
enum { HEIGHTS = 500, SPEEDS = 24 };
// A player falls from the peak of a flight, or as a glide ends, or as the last one does, after a bhop.
enum Fall { PEAK, GLIDE, LAST, FALLS };
// So many empty rows are above and below a map, so that no step has to look where it ends.
enum { BORDER = 32 };
// The longest window that is looked for, the most pitches of a slingshot, and how many share an area.
enum { WINDOW = 64, DIALS = 256, TOGETHER = 4 };
enum Kind { SLING, SUPERJUMP, CANCEL };

static inline float higher(float a, float b) { return a > b ? a : b; }
static inline float lower(float a, float b) { return a < b ? a : b; }

static float look(const float *table, float at) {
  at = lower(higher(at, 0), TICKS - 1.01f);
  int i = (int)at;
  return table[i] + (at - i) * (table[i + 1] - table[i]);
}

// How fast a launch is over the ground, for how long it keeps that speed, and how far from the
// launch the player may already be at the start.
typedef struct { float speed, kept, spread; } Travel;

// How far a player gets over the ground at most.
static float travelled(const Scene *s, const Travel *t, float time) {
  const World *w = &s->w;
  float faster = lower(time, (w->run - t->speed) / w->accel), late = higher(0, time - t->kept);
  if (t->speed <= w->run) return w->run * (time - faster) + t->speed * faster + w->accel * faster * faster / 2;
  return t->speed * (time - late) + w->run * late + (t->speed - w->run) * look(s->t.drain, late / w->tick);
}

// How fast a player is over the ground after some time at most, as one of the speeds.
static int pace(const Scene *s, const Travel *t, float time) {
  float speed = (travelled(s, t, time + s->w.tick) - travelled(s, t, time)) / s->w.tick;
  return (int)lower(SPEEDS - 1, ceilf(speed / s->w.fastest * (SPEEDS - 1)));
}
static Travel paced(const Scene *s, int speed) { return (Travel){speed * s->w.fastest / (SPEEDS - 1), 0, 0}; }

// A rise to a peak, and a fall from there if it doesn't glide, which may begin with some speed: that of
// a fall that is already so long. One that begins without a rise is a bit early.
typedef struct { float from, climb, summit, peak, shift, early; int glides; } Arc;

static float fallen(const Scene *s, float time, float shift, float early) {
  float a = shift / s->w.tick, b = (time + shift) / s->w.tick;
  return look(s->t.fall, b) - look(s->t.fall, a) - early * (look(s->t.speed, b) - look(s->t.speed, a));
}

static float falls(const Scene *s, float far, float shift, float early) {
  float whole = far + look(s->t.fall, shift / s->w.tick), time = look(s->t.falling, 64 * sqrtf(whole));
  float off = early * (look(s->t.speed, time / s->w.tick) - look(s->t.speed, shift / s->w.tick));
  return look(s->t.falling, 64 * sqrtf(higher(0, whole + off))) - shift;
}

// How long a glide takes for a height.
static float sinks(const World *w, float far) { return w->lag + higher(0, far) / w->sinking; }

typedef struct { float x, z, radius; } Circle;

#define WORDS 2
#define MAP(name) coarse##name
#include "map.h"
#undef WORDS
#undef MAP
#define WORDS 4
#define MAP(name) fine##name
#include "map.h"

typedef struct {
  coarseMap coarse;
  fineMap fine;
  Scene s;
  char known[2 * WINDOW][DIALS];  // what a search has found out about the launches at each tick
} Maps;

enum { UNKNOWN, MAYBE, FAILS, WORKS };

// Whether one of the launches at a tick, from a pitch on, could work.
static int could(Maps *m, const float *speeds, const float *pull, int kind, int after, int dial, int count) {
  const World *w = &m->s.w;
  int n = 0, all = (int)w->launches;
  Arc arcs[TOGETHER];
  Travel t = {0, kind == SLING ? w->boost : 0, pull[6]};
  for (int k = 0; k < count; k++) {
    const float *v = speeds + LAUNCH * (((int)lower(after, w->charged) - 1) * all + (kind == SLING ? (int)lower(dial + 2 * k, all - 2) : all - 1));
    float upward = kind == CANCEL ? pull[4] - w->gravity * w->tick : v[1], dives = kind != CANCEL && upward < 0;
    float climb = higher(0, dives ? 0 : upward + w->gravity * w->tick / 2), rise = climb / w->gravity;
    // A cancel on the way down is as high as if the player had stopped there.
    arcs[n++] = (Arc){pull[1], climb, rise, pull[1] + climb * rise / 2, dives ? v[2] : 0, dives ? w->tick / 2 : 0, !dives};
    t.speed = higher(t.speed, kind == SLING ? v[0] : kind == CANCEL ? sqrtf(pull[3] * pull[3] + pull[5] * pull[5]) : 0);
  }
  return coarseflies(&m->s, &m->coarse, pull, arcs, n, &t) && fineflies(&m->s, &m->fine, pull, arcs, n, &t);
}

// A search for launches of a kind out of one GA.
typedef struct { Maps *m; const float *speeds, *pulls; int ticks; enum Kind kind; int after; } Search;

// Whether a launch works that is so many ticks after the one of the search.
static int works(const Search *s, int later, int dial) {
  int after = s->after + later;
  if (after < 1 || after > s->ticks) return 0;
  char *known = s->m->known[later + WINDOW];
  const float *pull = s->pulls + PULL * (after - 1);
  if (dial < 0) dial = 0;
  if (known[dial] == UNKNOWN && s->kind == SLING && dial % 2 == 0) {
    // Every other one is looked for first, so those are looked at together.
    int first = dial / 8 * 8, some = could(s->m, s->speeds, pull, SLING, after, first, TOGETHER);
    for (int k = first; k < first + 8; k += 2) known[k] = some ? MAYBE : FAILS;
  }
  if (known[dial] == UNKNOWN || known[dial] == MAYBE) known[dial] = could(s->m, s->speeds, pull, s->kind, after, dial, 1) ? WORKS : FAILS;
  return known[dial] == WORKS;
}

// Whether launches could work on so many ticks in a row around the search's, with the aim to one of its
// sides. In a long row it only looks at some ticks, and takes those in between for working.
static int row(const Search *s, int dial) {
  int window = (int)s->m->s.w.window, stride = 1 + window / 8;
  if (!works(s, 0, dial)) return 0;
  for (int side = -1; side <= 1; side += 2) {
    int beside = s->kind == SLING ? dial + side : dial, ticks = 1;
    if (!works(s, 0, beside)) continue;
    for (int way = -stride; way <= stride; way += 2 * stride) {
      int off = way;
      while (ticks + abs(off) <= window && works(s, off, dial) && works(s, off, beside)) off += way;
      ticks += abs(off) - 1;
    }
    if (ticks >= window) return 1;
  }
  return 0;
}

Maps *steer_maps(const Tables *t, const World *w, const float *solids, const float *grounds) {
  Maps *m = aligned_alloc(_Alignof(Maps), sizeof *m);
  m->s = (Scene){*t, *w, malloc(((int)w->grounds + 1) * sizeof(float))};
  memcpy(m->s.grounds, grounds, (int)w->grounds * sizeof(float));
  coarsedraw(&m->s, solids, &m->coarse), finedraw(&m->s, solids, &m->fine);
  return m;
}

void steer_free(Maps *m) {
  coarsefree(&m->s, &m->coarse), finefree(&m->s, &m->fine), free(m->s.grounds), free(m);
}

// Looks at all launches of a kind at one tick, and at those around it if one works. With a pitch it only
// looks at that launch.
int steer_search(Maps *m, const float *speeds, const float *pulls, int ticks, int kind, int after, int dial) {
  Search s = {m, speeds, pulls, ticks, kind, after};
  memset(m->known, UNKNOWN, sizeof m->known);
  if (dial >= 0) return works(&s, 0, dial);
  for (dial = 0; dial < (kind == SLING ? (int)m->s.w.launches - 1 : 1); dial += 2)
    if (row(&s, dial)) return 1;
  return 0;
}
