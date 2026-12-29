// The areas and flights of steer.c for a map with some number of cells. It is included once for each.

#define Row MAP(Row)
#define Area MAP(Area)
#define Map MAP(Map)
#define CELLS (64 * WORDS)
#define ROWS (CELLS + 2 * BORDER)
#if WORDS == 2
#define TO_NEXT 2, 0
#define TO_LAST 1, 2
#else
#define TO_NEXT 4, 0, 1, 2
#define TO_LAST 1, 2, 3, 4
#endif

typedef uint64_t Row __attribute__((vector_size(8 * WORDS)));
typedef struct { Row rows[ROWS]; int first, last; } Area;

typedef struct {
  float cell, x, z;
  Area *solid, *floor;  // with room around the solids, and where to bhop on each ground or bump into each solid
  float *top, *bottom;
  Row past[CELLS + 1];  // the cells from one on
  Area *spare;  // to work with: they are too large for the stack
  // From where a player gets to the checkpoint by letting go of a glide, for each height and speed, without
  // a bhop and with one, and from where by a bhop off each ground, for each speed. Only made when needed.
  Area **ends, **hops;
} Map;

// * Areas

static inline Row MAP(left)(Row r, int n) { return r << n | __builtin_shufflevector(r, (Row){0}, TO_NEXT) >> 1 >> (63 - n); }
static inline Row MAP(right)(Row r, int n) { return r >> n | __builtin_shufflevector(r, (Row){0}, TO_LAST) << 1 << (63 - n); }
static inline int MAP(some)(Row r) {
  uint64_t bits = 0;
  for (int i = 0; i < WORDS; i++) bits |= r[i];
  return bits != 0;
}

// The cells of a row from one up to another.
static inline Row MAP(cells)(const Map *m, float from, float to) {
  return m->past[(int)higher(0, lower(CELLS, from))] & ~m->past[(int)higher(0, lower(CELLS, to))];
}

static int MAP(trim)(Area *a) {
  while (a->first <= a->last && !MAP(some)(a->rows[a->first])) a->first++;
  while (a->first <= a->last && !MAP(some)(a->rows[a->last])) a->last--;
  return a->first <= a->last;
}

// Keeps the cells that a circle touches.
static int MAP(keep)(const Map *m, Area *a, const Circle *c) {
  float radius = c->radius / m->cell, x = (c->x - m->x) / m->cell, z = (c->z - m->z) / m->cell;
  if (radius < 0) return 0;
  a->first = (int)higher(a->first, floorf(z - radius)), a->last = (int)lower(a->last, floorf(z + radius));
  for (int i = a->first; i <= a->last; i++) {
    float off = higher(0, higher(i - z, z - i - 1)), half = sqrtf(higher(0, radius * radius - off * off));
    a->rows[i] &= MAP(cells)(m, x - half, x + half + 1);
  }
  return MAP(trim)(a);
}

// All that a circle touches.
static int MAP(round)(const Map *m, const Circle *c, Area *a) {
  a->first = BORDER, a->last = ROWS - BORDER - 1;
  for (int i = 0; i < ROWS; i++) a->rows[i] = m->past[0];
  return MAP(keep)(m, a, c);
}

static void MAP(unite)(Area *a, const Area *b) {
  if (b->first > b->last) return;
  if (a->first > a->last) a->first = b->first, a->last = b->first - 1;
  while (a->first > b->first) a->rows[--a->first] = (Row){0};
  while (a->last < b->last) a->rows[++a->last] = (Row){0};
  for (int i = b->first; i <= b->last; i++) a->rows[i] |= b->rows[i];
}

static int MAP(meets)(const Area *a, const Area *b) {
  Row both = {0};
  for (int i = a->first > b->first ? a->first : b->first; i <= a->last && i <= b->last; i++) both |= a->rows[i] & b->rows[i];
  return MAP(some)(both);
}

// All cells that have a point which is at most so far from one of an area's. That is never further than the
// map's border is wide, so there is always room for the rows.
static void MAP(grow)(const Map *m, const Area *a, float far, Area *out) {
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
      row |= MAP(left)(row, more[k]) | MAP(right)(row, more[k]);
      for (; off >= to[k]; off--) out->rows[i - off] |= row, out->rows[i + off] |= row;
    }
  }
  out->first = out->first > BORDER ? out->first : BORDER, out->last = out->last < ROWS - BORDER - 1 ? out->last : ROWS - BORDER - 1;
}

// * The map of a section

// The cells that are inside of some sides moved out by some room: all of a cell, or any of it.
static void MAP(fill)(const Map *m, const float *side, int n, float room, int whole, Area *a) {
  for (int i = BORDER; i < ROWS - BORDER; i++) {
    float from = 0, to = CELLS * m->cell, z = m->z + i * m->cell;
    for (const float *f = side; f < side + 3 * n; f += 3) {
      float near = f[1] * z, far = f[1] * (z + m->cell);
      float left = f[2] + room - f[0] * m->x - (whole ? higher(near, far) : lower(near, far));
      if (f[0] > 1e-6f) to = lower(to, left / f[0]);
      else if (f[0] < -1e-6f) from = higher(from, left / f[0]);
      else if (left < 0) to = -1;
    }
    from /= m->cell, to /= m->cell;
    if (from <= to) a->rows[i] |= whole ? MAP(cells)(m, ceilf(from), higher(ceilf(from), floorf(to))) : MAP(cells)(m, from, to + 1);
  }
  a->first = BORDER, a->last = ROWS - BORDER - 1;
}

static Area *MAP(areas)(int n) {
  Area *a = aligned_alloc(_Alignof(Area), (n + 1) * sizeof(Area));
  memset(a, 0, n * sizeof(Area));
  for (int i = 0; i < n; i++) a[i].last = -1;
  return a;
}

// A solid is its top, its bottom, and how many sides it has, then the sides.
static void MAP(draw)(const Scene *s, const float *solid, Map *m) {
  int n = (int)s->w.solids, grounds = (int)s->w.grounds;
  *m = (Map){.cell = s->w.size / CELLS, .x = s->w.left, .z = s->w.back - BORDER * s->w.size / CELLS};
  m->solid = MAP(areas)(n), m->floor = MAP(areas)(grounds + n), m->spare = MAP(areas)(7);
  m->ends = calloc(FALLS * HEIGHTS * SPEEDS, sizeof(Area *)), m->hops = calloc((grounds + n + 1) * SPEEDS, sizeof(Area *));
  m->top = malloc((n + 1) * sizeof(float)), m->bottom = malloc((n + 1) * sizeof(float));
  for (int i = 0; i <= CELLS; i++)
    for (int k = 0; k < WORDS; k++) m->past[i][k] = i >= 64 * (k + 1) ? 0 : i <= 64 * k ? ~0ull : ~0ull << (i % 64);
  for (int i = 0; i < n; solid += 3 + 3 * (int)solid[2], i++) {
    m->top[i] = solid[0] - s->w.lift, m->bottom[i] = solid[1] + NEAR;
    MAP(fill)(m, solid + 3, (int)solid[2], SPARE, 1, &m->solid[i]), MAP(trim)(&m->solid[i]);
    MAP(fill)(m, solid + 3, (int)solid[2], 0, 0, &m->floor[grounds + i]);
    for (int g = 0; g < grounds; g++)
      if (solid[0] == s->grounds[g]) MAP(fill)(m, solid + 3, (int)solid[2], s->w.edge - s->w.body, 0, &m->floor[g]);
  }
}

static void MAP(free)(const Scene *s, Map *m) {
  for (int i = 0; i < FALLS * HEIGHTS * SPEEDS; i++) free(m->ends[i]);
  for (int i = 0; i < (int)(s->w.grounds + s->w.solids) * SPEEDS; i++) free(m->hops[i]);
  free(m->ends), free(m->hops), free(m->spare), free(m->solid), free(m->floor), free(m->top), free(m->bottom);
}

// * Flights

// Cuts out the solids at some heights. Says whether any is left, and that it isn't whole if some was cut.
static int MAP(block)(const Scene *s, const Map *m, Area *a, float lowest, float highest, int *whole) {
  for (int k = 0; k < (int)s->w.solids; k++) {
    const Area *b = &m->solid[k];
    if (highest >= m->top[k] || lowest <= m->bottom[k] || !MAP(meets)(a, b)) continue;
    *whole = 0;
    for (int i = a->first > b->first ? a->first : b->first; i <= a->last && i <= b->last; i++) a->rows[i] &= ~b->rows[i];
  }
  return MAP(trim)(a);
}

static const Area *MAP(hop)(const Scene *s, Map *m, int g, int speed);

// Adds from where the player gets to a ground by falling to it, or to the checkpoint for no ground. The
// fall can start anywhere between two heights. Uses two areas.
static void MAP(fall)(const Scene *s, Map *m, int g, float lowest, float highest, float shift, float early, int speed, Area *out, Area *one) {
  const World *w = &s->w;
  Area *a = one;
  float to = g < 0 ? w->target : s->grounds[g] - s->w.lift, step = STEP * w->tick;
  if (highest <= to) return;
  Travel t = paced(s, speed);
  if (g < 0) MAP(round)(m, &(Circle){w->x, w->z, w->radius - SPARE}, a);
  else *a = *MAP(hop)(s, m, g, speed);
  if (a->first > a->last) return;
  float now = falls(s, highest - to, shift, early);
  for (int n = (int)ceilf(now / step) - 1; n >= 0; n--) {
    float then = n * step, down = fallen(s, then, shift, early);
    Area *b = a == one ? one + 1 : one;
    MAP(grow)(m, a, travelled(s, &t, now) - travelled(s, &t, then), b);
    if (!MAP(block)(s, m, b, lowest - down, highest - down, &(int){0})) return;
    a = b, now = then;
  }
  MAP(unite)(out, a);
}

// From where a player gets to the checkpoint by falling from a height, maybe with a bhop.
static const Area *MAP(end)(const Scene *s, Map *m, enum Fall kind, float height, int speed) {
  const World *w = &s->w;
  // Those from which even a bhop couldn't get up to the checkpoint are all the same.
  float base = w->target - w->jump * w->jump / w->gravity;
  int h = (int)higher(0, lower(HEIGHTS - 1, (height - base) / BAND));
  Area **known = &m->ends[(kind * HEIGHTS + h) * SPEEDS + speed];
  if (*known) return *known;
  Area *out = *known = MAP(areas)(1);
  float shift = kind == PEAK ? 0 : w->gliding, early = kind == PEAK ? 0 : -w->tick / 2;
  for (int g = -1; g < (kind == LAST ? 0 : (int)w->grounds); g++) {
    MAP(fall)(s, m, g, base + h * BAND, base + (h + 1) * BAND, shift, early, speed, out, m->spare + (kind == LAST ? 2 : 0));
  }
  return out;
}

// From where on a ground a player gets to the checkpoint with a bhop, or from where under a solid, which
// have the numbers after the grounds, if they bump into it on their way up.
static const Area *MAP(hop)(const Scene *s, Map *m, int g, int speed) {
  Area **known = &m->hops[g * SPEEDS + speed];
  if (*known) return *known;
  const World *w = &s->w;
  Area *out = *known = MAP(areas)(1);
  int bump = g >= (int)w->grounds;
  float jump = bump ? 0 : w->jump, from = bump ? m->bottom[g - (int)w->grounds] : s->grounds[g];
  float rise = jump / w->gravity, peak = from + jump * rise / 2, step = STEP * w->tick;
  if (peak <= w->target) return out;
  Travel t = paced(s, speed);
  // The flight is cut at its summit. Later cuts are where a glide can end.
  int before = (int)ceilf(rise / step), after = (int)ceilf(sinks(w, peak - w->target) / step);
  float now = rise + after * step;
  for (int n = before + after; n >= 0; n--) {
    float then = n < before ? n * step : rise + (n - before) * step, since = then - rise;
    if (out->first <= out->last) {
      m->spare[2] = *out;
      MAP(grow)(m, m->spare + 2, travelled(s, &t, now) - travelled(s, &t, then), out);
    }
    float height = since < 0 ? from + jump * then - w->gravity * then * then / 2 : peak - look(s->t.glide, since / w->tick);
    if (since >= 0 && height > w->target) MAP(unite)(out, MAP(end)(s, m, LAST, height, pace(s, &t, then)));
    if (n == before) MAP(fall)(s, m, -1, peak, peak, 0, 0, speed, out, m->spare + 2);
    if (n > 0) MAP(block)(s, m, out, height, height, &(int){0});
    now = then;
  }
  for (int i = out->first; i <= out->last; i++) out->rows[i] &= m->floor[g].rows[i];
  MAP(trim)(out);
  return out;
}

// Whether one of some arcs could get into the checkpoint, by letting go of a glide at some time, and maybe
// with a bhop. They share an area, for the fastest, that is cut where a solid is in the way of all.
static int MAP(flies)(const Scene *s, Map *m, const float *pull, const Arc *arcs, int count, const Travel *t) {
  const World *w = &s->w;
  float rise = w->jump / w->gravity, step = STEP * w->tick;
  // The checkpoint, or from how far a bhop could get there.
  float radius = w->radius - SPARE, low = w->target, last = 0, far = 0, top = -FAR;
  for (int g = 0; g < (int)w->grounds; g++) {
    float high = s->grounds[g] + w->jump * rise / 2;
    if (high <= w->target) continue;
    low = lower(low, s->grounds[g]);
    radius = higher(radius, w->radius - SPARE + travelled(s, &(Travel){t->speed, 0, 0}, rise + sinks(w, high - w->target)));
  }
  for (const Arc *a = arcs; a < arcs + count; a++) top = higher(top, a->peak), last = higher(last, travelled(s, t, a->summit + sinks(w, a->peak - low)));
  if (top <= low - w->lift) return 0;
  Area *here = m->spare + 4, *next = here + 1, *out = here + 2;
  Circle behind = {pull[0], pull[2], t->spread + 0.001f};
  if (!MAP(round)(m, &behind, here)) return 0;
  enum { CLIMBS, GLIDES, OVER } phase[TOGETHER] = {CLIMBS};
  int whole = 1;  // until something is cut out, it is a circle
  for (int n = 0;; n++) {
    float now = n * step, then = now + step, before = far, lowest = FAR, highest = -FAR;
    float height[TOGETHER];
    far = travelled(s, t, then);
    if (whole) MAP(round)(m, &(Circle){pull[0], pull[2], t->spread + far}, next);
    else MAP(grow)(m, here, far - before, next);
    for (int k = 0; k < count; k++) {
      const Arc *a = arcs + k;
      // Without a glide it falls from the summit. A slingdown always does.
      if (phase[k] == CLIMBS && a->summit <= then) {
        const Area *from = out;
        out->first = 0, out->last = -1, phase[k] = a->glides ? GLIDES : OVER;
        if (a->glides) from = MAP(end)(s, m, PEAK, a->peak, pace(s, t, now));
        else
          for (int g = -1; g < (int)w->grounds; g++)
            MAP(fall)(s, m, g, a->peak, a->peak, a->shift, a->early, pace(s, t, now), out, m->spare);
        if (MAP(meets)(next, from)) return 1;
      }
      float was = a->from + a->climb * now - w->gravity * now * now / 2;
      height[k] = phase[k] == CLIMBS ? was + (a->climb - w->gravity * (now + step / 2)) * step : a->peak - look(s->t.glide, (then - a->summit) / w->tick);
      if (phase[k] == GLIDES && height[k] <= low) phase[k] = OVER;
      for (int b = 0; b < (int)w->solids; b++)
        if (now < a->summit && was <= m->bottom[b] && (phase[k] == CLIMBS ? height[k] : a->peak) > m->bottom[b] && MAP(meets)(next, MAP(hop)(s, m, (int)w->grounds + b, pace(s, t, now)))) return 1;
      if (phase[k] != OVER) lowest = lower(lowest, height[k]), highest = higher(highest, height[k]);
    }
    behind.radius = t->spread + far;
    if (lowest > highest || !MAP(keep)(m, next, &behind) || !MAP(keep)(m, next, &(Circle){w->x, w->z, radius + last - far}) || !MAP(block)(s, m, next, lowest, highest, &whole)) return 0;
    for (int k = 0; k < count; k++)
      if (phase[k] == GLIDES && MAP(meets)(next, MAP(end)(s, m, GLIDE, height[k], pace(s, t, then)))) return 1;
    Area *swap = here;
    here = next, next = swap;
  }
}

#undef Row
#undef Area
#undef Map
#undef CELLS
#undef ROWS
#undef TO_NEXT
#undef TO_LAST
