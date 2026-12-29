// Whether a player who steers could get through a section, on so many ticks in a row.
//
// A steered flight goes up and down like any other. Over the ground it can be anywhere that its speed
// gets it to by then, if no solid is in the way. Steering costs no time here, so this finds all that a
// player can do, and a bit more.
//
// An area over the ground is a bitmap, with a row of cells in a vector.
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

enum { WORDS = 4, CELLS = 64 * WORDS, ROWS = CELLS + 2 * BORDER };

typedef uint64_t Row __attribute__((vector_size(8 * WORDS)));
typedef struct { Row rows[ROWS]; int first, last; } Area;

// A section: what stays the same for all launches, and what has been found out about them.
typedef struct {
  Tables t;
  World w;
  float *grounds;
  float cell, x, z;
  Area *solid, *floor;  // with room around the solids, and where to bhop on each ground or bump into each solid
  float *top, *bottom;
  Row past[CELLS + 1];  // the cells from one on
  Area *spare;  // to work with: they are too large for the stack
  // From where a player gets to the checkpoint by letting go of a glide, for each height and speed, without
  // a bhop and with one, and from where by a bhop off each ground, for each speed. Only made when needed.
  Area **ends, **hops;
  char known[2 * WINDOW][DIALS];  // for a search, about the launches at each tick
} Map;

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
static float travelled(const Map *m, const Travel *t, float time) {
  const World *w = &m->w;
  float faster = lower(time, (w->run - t->speed) / w->accel), late = higher(0, time - t->kept);
  if (t->speed <= w->run) return w->run * (time - faster) + t->speed * faster + w->accel * faster * faster / 2;
  return t->speed * (time - late) + w->run * late + (t->speed - w->run) * look(m->t.drain, late / w->tick);
}

// How fast a player is over the ground after some time at most, as one of the speeds.
static int pace(const Map *m, const Travel *t, float time) {
  float speed = (travelled(m, t, time + m->w.tick) - travelled(m, t, time)) / m->w.tick;
  return (int)lower(SPEEDS - 1, ceilf(speed / m->w.fastest * (SPEEDS - 1)));
}
static Travel paced(const Map *m, int speed) { return (Travel){speed * m->w.fastest / (SPEEDS - 1), 0, 0}; }

// A rise to a peak, and a fall from there if it doesn't glide, which may begin with some speed: that of
// a fall that is already so long. One that begins without a rise is a bit early.
typedef struct { float from, climb, summit, peak, shift, early; int glides; } Arc;

static float fallen(const Map *m, float time, float shift, float early) {
  float a = shift / m->w.tick, b = (time + shift) / m->w.tick;
  return look(m->t.fall, b) - look(m->t.fall, a) - early * (look(m->t.speed, b) - look(m->t.speed, a));
}

static float falls(const Map *m, float far, float shift, float early) {
  float whole = far + look(m->t.fall, shift / m->w.tick), time = look(m->t.falling, 64 * sqrtf(whole));
  float off = early * (look(m->t.speed, time / m->w.tick) - look(m->t.speed, shift / m->w.tick));
  return look(m->t.falling, 64 * sqrtf(higher(0, whole + off))) - shift;
}

// How long a glide takes for a height.
static float sinks(const World *w, float far) { return w->lag + higher(0, far) / w->sinking; }

typedef struct { float x, z, radius; } Circle;

// * Areas

static inline Row left(Row r, int n) { return r << n | __builtin_shufflevector(r, (Row){0}, 4, 0, 1, 2) >> 1 >> (63 - n); }
static inline Row right(Row r, int n) { return r >> n | __builtin_shufflevector(r, (Row){0}, 1, 2, 3, 4) << 1 << (63 - n); }
static inline int some(Row r) { return (r[0] | r[1] | r[2] | r[3]) != 0; }

// The cells of a row from one up to another.
static inline Row cells(const Map *m, float from, float to) {
  return m->past[(int)higher(0, lower(CELLS, from))] & ~m->past[(int)higher(0, lower(CELLS, to))];
}

static int trim(Area *a) {
  while (a->first <= a->last && !some(a->rows[a->first])) a->first++;
  while (a->first <= a->last && !some(a->rows[a->last])) a->last--;
  return a->first <= a->last;
}

// Keeps the cells that a circle touches.
static int keep(const Map *m, Area *a, const Circle *c) {
  float radius = c->radius / m->cell, x = (c->x - m->x) / m->cell, z = (c->z - m->z) / m->cell;
  if (radius < 0) return 0;
  a->first = (int)higher(a->first, floorf(z - radius)), a->last = (int)lower(a->last, floorf(z + radius));
  for (int i = a->first; i <= a->last; i++) {
    float off = higher(0, higher(i - z, z - i - 1)), half = sqrtf(higher(0, radius * radius - off * off));
    a->rows[i] &= cells(m, x - half, x + half + 1);
  }
  return trim(a);
}

// All that a circle touches.
static int disc(const Map *m, const Circle *c, Area *a) {
  a->first = BORDER, a->last = CELLS + BORDER - 1;
  for (int i = a->first; i <= a->last; i++) a->rows[i] = m->past[0];
  return keep(m, a, c);
}

static void unite(Area *a, const Area *b) {
  if (b->first > b->last) return;
  if (a->first > a->last) a->first = b->first, a->last = b->first - 1;
  while (a->first > b->first) a->rows[--a->first] = (Row){0};
  while (a->last < b->last) a->rows[++a->last] = (Row){0};
  for (int i = b->first; i <= b->last; i++) a->rows[i] |= b->rows[i];
}

static int meets(const Area *a, const Area *b) {
  Row both = {0};
  for (int i = a->first > b->first ? a->first : b->first; i <= a->last && i <= b->last; i++) both |= a->rows[i] & b->rows[i];
  return some(both);
}

// All cells that have a point which is at most so far from one of an area's. That is never further than the
// map's border is wide, so there is always room for the rows.
static void grow(const Map *m, const Area *a, float far, Area *out) {
  // Spreads each row sideways, further and further, and each time adds it to the rows from so far above and
  // below it on that it reaches by then, up to those of the time before.
  int more[2 * BORDER], to[2 * BORDER], n = 0, wide = 0;
  float r = lower(far / m->cell, BORDER - 2);
  int high = (int)r + 1;
  for (int off = high; off >= 0; off--) {
    float near = higher(0, off - 1);
    for (int next = (int)sqrtf(r * r - near * near) + 1; wide < next; n++) more[n] = next - wide <= wide ? next - wide : wide + 1, wide += more[n], to[n] = off + 1;
    to[n - 1] = off;
  }
  out->first = a->first - high, out->last = a->last + high;
  for (int i = out->first; i <= out->last; i++) out->rows[i] = (Row){0};
  for (int i = a->first; i <= a->last; i++) {
    Row row = a->rows[i];
    for (int k = 0, off = high; k < n; k++) {
      row |= left(row, more[k]) | right(row, more[k]);
      for (; off >= to[k]; off--) out->rows[i - off] |= row, out->rows[i + off] |= row;
    }
  }
  out->first = (int)higher(out->first, BORDER), out->last = (int)lower(out->last, CELLS + BORDER - 1);
  for (int i = out->first; i <= out->last; i++) out->rows[i] &= m->past[0];
}

// * The map of a section

// The cells that are inside of some sides moved out by some room: all of a cell, or any of it.
static void fill(const Map *m, const float *side, int n, float room, int whole, Area *a) {
  for (int i = BORDER; i < CELLS + BORDER; i++) {
    float from = 0, to = CELLS * m->cell, z = m->z + i * m->cell;
    for (const float *f = side; f < side + 3 * n; f += 3) {
      float near = f[1] * z, far = f[1] * (z + m->cell);
      float left = f[2] + room - f[0] * m->x - (whole ? higher(near, far) : lower(near, far));
      if (f[0] > 1e-6f) to = lower(to, left / f[0]);
      else if (f[0] < -1e-6f) from = higher(from, left / f[0]);
      else if (left < 0) to = -1;
    }
    from /= m->cell, to /= m->cell;
    if (from <= to) a->rows[i] |= whole ? cells(m, ceilf(from), higher(ceilf(from), floorf(to))) : cells(m, from, to + 1);
  }
  a->first = BORDER, a->last = CELLS + BORDER - 1;
}

static Area *areas(int n) {
  Area *a = aligned_alloc(_Alignof(Area), (n + 1) * sizeof(Area));
  memset(a, 0, n * sizeof(Area));
  for (int i = 0; i < n; i++) a[i].last = -1;
  return a;
}

// A solid is its top, its bottom, and how many sides it has, then the sides.
Map *steer_map(const Tables *t, const World *w, const float *solid, const float *grounds) {
  Map *m = aligned_alloc(_Alignof(Map), sizeof *m);
  int n = (int)w->solids, count = (int)w->grounds;
  memset(m, 0, sizeof *m);
  m->t = *t, m->w = *w, m->cell = w->size / CELLS, m->x = w->left, m->z = w->back - BORDER * m->cell;
  m->solid = areas(n), m->floor = areas(count + n), m->spare = areas(7);
  m->ends = calloc(FALLS * HEIGHTS * SPEEDS, sizeof(Area *)), m->hops = calloc((count + n + 1) * SPEEDS, sizeof(Area *));
  m->top = malloc((n + 1) * sizeof(float)), m->bottom = malloc((n + 1) * sizeof(float));
  m->grounds = malloc((count + 1) * sizeof(float)), memcpy(m->grounds, grounds, count * sizeof(float));
  for (int i = 0; i < CELLS; i++)
    for (int k = i; k < CELLS; k++) m->past[i][k / 64] |= 1ull << (k % 64);
  for (int i = 0; i < n; solid += 3 + 3 * (int)solid[2], i++) {
    m->top[i] = solid[0] - w->lift, m->bottom[i] = solid[1] + NEAR;
    fill(m, solid + 3, (int)solid[2], SPARE, 1, &m->solid[i]), trim(&m->solid[i]);
    fill(m, solid + 3, (int)solid[2], 0, 0, &m->floor[count + i]);
    for (int g = 0; g < count; g++)
      if (solid[0] == grounds[g]) fill(m, solid + 3, (int)solid[2], w->edge - w->body, 0, &m->floor[g]);
  }
  return m;
}

void steer_free(Map *m) {
  for (int i = 0; i < FALLS * HEIGHTS * SPEEDS; i++) free(m->ends[i]);
  for (int i = 0; i < (int)(m->w.grounds + m->w.solids) * SPEEDS; i++) free(m->hops[i]);
  free(m->ends), free(m->hops), free(m->spare), free(m->solid), free(m->floor), free(m->top), free(m->bottom), free(m->grounds), free(m);
}

// * Flights

// Cuts out the solids at some heights. Says whether any is left, and that it isn't whole if some was cut.
static int block(const Map *m, Area *a, float lowest, float highest, int *whole) {
  for (int k = 0; k < (int)m->w.solids; k++) {
    const Area *b = &m->solid[k];
    if (highest >= m->top[k] || lowest <= m->bottom[k] || !meets(a, b)) continue;
    *whole = 0;
    for (int i = a->first > b->first ? a->first : b->first; i <= a->last && i <= b->last; i++) a->rows[i] &= ~b->rows[i];
  }
  return trim(a);
}

static const Area *hop(Map *m, int g, int speed);

// Adds from where the player gets to a ground by falling to it, or to the checkpoint for no ground. The
// fall can start anywhere between two heights. Uses two areas.
static void fall(Map *m, int g, float lowest, float highest, float shift, float early, int speed, Area *out, Area *one) {
  const World *w = &m->w;
  Area *a = one;
  float to = g < 0 ? w->target : m->grounds[g] - m->w.lift, step = STEP * w->tick;
  if (highest <= to) return;
  Travel t = paced(m, speed);
  if (g < 0) disc(m, &(Circle){w->x, w->z, w->radius - SPARE}, a);
  else *a = *hop(m, g, speed);
  if (a->first > a->last) return;
  float now = falls(m, highest - to, shift, early);
  for (int n = (int)ceilf(now / step) - 1; n >= 0; n--) {
    float then = n * step, down = fallen(m, then, shift, early);
    Area *b = a == one ? one + 1 : one;
    grow(m, a, travelled(m, &t, now) - travelled(m, &t, then), b);
    if (!block(m, b, lowest - down, highest - down, &(int){0})) return;
    a = b, now = then;
  }
  unite(out, a);
}

// From where a player gets to the checkpoint by falling from a height, maybe with a bhop.
static const Area *end(Map *m, enum Fall kind, float height, int speed) {
  const World *w = &m->w;
  // Those from which even a bhop couldn't get up to the checkpoint are all the same.
  float base = w->target - w->jump * w->jump / w->gravity;
  int h = (int)higher(0, lower(HEIGHTS - 1, (height - base) / BAND));
  Area **known = &m->ends[(kind * HEIGHTS + h) * SPEEDS + speed];
  if (*known) return *known;
  Area *out = *known = areas(1);
  float shift = kind == PEAK ? 0 : w->gliding, early = kind == PEAK ? 0 : -w->tick / 2;
  for (int g = -1; g < (kind == LAST ? 0 : (int)w->grounds); g++) {
    fall(m, g, base + h * BAND, base + (h + 1) * BAND, shift, early, speed, out, m->spare + (kind == LAST ? 2 : 0));
  }
  return out;
}

// From where on a ground a player gets to the checkpoint with a bhop, or from where under a solid, which
// have the numbers after the grounds, if they bump into it on their way up.
static const Area *hop(Map *m, int g, int speed) {
  Area **known = &m->hops[g * SPEEDS + speed];
  if (*known) return *known;
  const World *w = &m->w;
  Area *out = *known = areas(1);
  int bump = g >= (int)w->grounds;
  float jump = bump ? 0 : w->jump, from = bump ? m->bottom[g - (int)w->grounds] : m->grounds[g];
  float rise = jump / w->gravity, peak = from + jump * rise / 2, step = STEP * w->tick;
  if (peak <= w->target) return out;
  Travel t = paced(m, speed);
  // The flight is cut at its summit. Later cuts are where a glide can end.
  int before = (int)ceilf(rise / step), after = (int)ceilf(sinks(w, peak - w->target) / step);
  float now = rise + after * step;
  for (int n = before + after; n >= 0; n--) {
    float then = n < before ? n * step : rise + (n - before) * step, since = then - rise;
    if (out->first <= out->last) {
      m->spare[2] = *out;
      grow(m, m->spare + 2, travelled(m, &t, now) - travelled(m, &t, then), out);
    }
    float height = since < 0 ? from + jump * then - w->gravity * then * then / 2 : peak - look(m->t.glide, since / w->tick);
    if (since >= 0 && height > w->target) unite(out, end(m, LAST, height, pace(m, &t, then)));
    if (n == before) fall(m, -1, peak, peak, 0, 0, speed, out, m->spare + 2);
    if (n > 0) block(m, out, height, height, &(int){0});
    now = then;
  }
  for (int i = out->first; i <= out->last; i++) out->rows[i] &= m->floor[g].rows[i];
  trim(out);
  return out;
}

// Whether one of some arcs could get into the checkpoint, by letting go of a glide at some time, and maybe
// with a bhop. They share an area, for the fastest, that is cut where a solid is in the way of all.
static int flies(Map *m, const float *pull, const Arc *arcs, int count, const Travel *t) {
  const World *w = &m->w;
  float rise = w->jump / w->gravity, step = STEP * w->tick;
  // The checkpoint, or from how far a bhop could get there.
  float radius = w->radius - SPARE, low = w->target, last = 0, far = 0, top = -FAR;
  for (int g = 0; g < (int)w->grounds; g++) {
    float high = m->grounds[g] + w->jump * rise / 2;
    if (high <= w->target) continue;
    low = lower(low, m->grounds[g]);
    radius = higher(radius, w->radius - SPARE + travelled(m, &(Travel){t->speed, 0, 0}, rise + sinks(w, high - w->target)));
  }
  for (const Arc *a = arcs; a < arcs + count; a++) top = higher(top, a->peak), last = higher(last, travelled(m, t, a->summit + sinks(w, a->peak - low)));
  if (top <= low - w->lift) return 0;
  Area *here = m->spare + 4, *next = here + 1, *out = here + 2;
  Circle behind = {pull[0], pull[2], t->spread + 0.001f};
  if (!disc(m, &behind, here)) return 0;
  enum { CLIMBS, GLIDES, OVER } phase[TOGETHER] = {CLIMBS};
  int whole = 1;  // until something is cut out, it is a circle
  for (int n = 0;; n++) {
    float now = n * step, then = now + step, before = far, lowest = FAR, highest = -FAR;
    float height[TOGETHER];
    far = travelled(m, t, then);
    if (whole) disc(m, &(Circle){pull[0], pull[2], t->spread + far}, next);
    else grow(m, here, far - before, next);
    for (int k = 0; k < count; k++) {
      const Arc *a = arcs + k;
      // Without a glide it falls from the summit. A slingdown always does.
      if (phase[k] == CLIMBS && a->summit <= then) {
        const Area *from = out;
        out->first = 0, out->last = -1, phase[k] = a->glides ? GLIDES : OVER;
        if (a->glides) from = end(m, PEAK, a->peak, pace(m, t, now));
        else
          for (int g = -1; g < (int)w->grounds; g++)
            fall(m, g, a->peak, a->peak, a->shift, a->early, pace(m, t, now), out, m->spare);
        if (meets(next, from)) return 1;
      }
      float was = a->from + a->climb * now - w->gravity * now * now / 2;
      height[k] = phase[k] == CLIMBS ? was + (a->climb - w->gravity * (now + step / 2)) * step : a->peak - look(m->t.glide, (then - a->summit) / w->tick);
      if (phase[k] == GLIDES && height[k] <= low) phase[k] = OVER;
      for (int b = 0; b < (int)w->solids; b++)
        if (now < a->summit && was <= m->bottom[b] && (phase[k] == CLIMBS ? height[k] : a->peak) > m->bottom[b] && meets(next, hop(m, (int)w->grounds + b, pace(m, t, now)))) return 1;
      if (phase[k] != OVER) lowest = lower(lowest, height[k]), highest = higher(highest, height[k]);
    }
    behind.radius = t->spread + far;
    if (lowest > highest || !keep(m, next, &behind) || !keep(m, next, &(Circle){w->x, w->z, radius + last - far}) || !block(m, next, lowest, highest, &whole)) return 0;
    for (int k = 0; k < count; k++)
      if (phase[k] == GLIDES && meets(next, end(m, GLIDE, height[k], pace(m, t, then)))) return 1;
    Area *swap = here;
    here = next, next = swap;
  }
}

enum { UNKNOWN, MAYBE, FAILS, WORKS };

// Whether one of the launches at a tick, from a pitch on, could work.
static int could(Map *m, const float *speeds, const float *pull, int kind, int after, int dial, int count) {
  const World *w = &m->w;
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
  return flies(m, pull, arcs, n, &t);
}

// A search for launches of a kind out of one GA.
typedef struct { Map *m; const float *speeds, *pulls; int ticks; enum Kind kind; int after; } Search;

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
  int window = (int)s->m->w.window, stride = 1 + window / 8;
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

// Looks at all launches of a kind at one tick, and at those around it if one works. With a pitch it only
// looks at that launch.
int steer_search(Map *m, const float *speeds, const float *pulls, int ticks, int kind, int after, int dial) {
  Search s = {m, speeds, pulls, ticks, kind, after};
  memset(m->known, UNKNOWN, sizeof m->known);
  if (dial >= 0) return works(&s, 0, dial);
  for (dial = 0; dial < (kind == SLING ? (int)m->w.launches - 1 : 1); dial += 2)
    if (row(&s, dial)) return 1;
  return 0;
}
