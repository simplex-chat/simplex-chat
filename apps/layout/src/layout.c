#include "layout.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#include "solver.h"

#define BC_KEPT 4
#define BC_TERMS 4
#define BC_STERMS 8
#define BC_ENV 4
#define BC_ITEMS 16
#define BC_FAR 10000000.0
#define BC_LOST (-2)

typedef struct {
  float min[2], max[2], base[2];
  int intrinsic[2];
} bc_limits;

typedef struct {
  bc_limits limits;
  float size[2];
} bc_kept;

typedef struct {
  int target, count, next;
  bc_prop prop;
  bc_term terms[BC_TERMS];
  float offset;
  bool lost;
} bc_ref_entry;

typedef struct {
  int node;
  float outer, lo, hi, base, hyp, target, raw;
  bool frozen, measured;
} bc_item;

typedef struct {
  int container, count, op;
  bc_sterm terms[BC_STERMS];
  double constant, strength;
} bc_rel;

typedef struct {
  sv_solver *sv;
  int *children;
  int count, cw, ch, minw, maxw, minh, maxh, free0;
} bc_solve;

typedef struct {
  bc_style style;
  void *text;
  int parent, first, last, next;
  bool dirty, fresh, hidden, source, hidden_out, trail_after, removed, framed;
  bc_limits limits, wanted;
  bc_kept kept[BC_KEPT];
  int nkept, ring, ref_first, trailer_of, chosen, nfree, nrows;
  float lo[2], hi[2], size[2], pos[2], final[2], solved[4];
  bc_metrics metrics;
  float scale, trail_y;
  float *columns, *rows;
  bc_solve *solve;
  bc_frame frame;
} bc_node;

struct bc_tree {
  bc_measure measure;
  bc_range range;
  bc_clock clock;
  bc_node *nodes;
  int count, capacity, free_node;
  bc_ref_entry *refs;
  int nrefs, cap_refs, free_ref;
  bc_rel *rels;
  int nrels, cap_rels;
  int *changed;
  int nchanged, cap_changed;
  float env[BC_ENV];
  float point_scale;
  bool rtl, stale, failed, trails;
  bc_stats stats;
};

static float bound(float value, float lo, float hi) {
  return fmaxf(lo, fminf(value, hi));
}

static float resolve(bc_length length, float base, float fallback) {
  switch (length.unit) {
    case BC_POINTS:
      return length.value;
    case BC_PERCENT:
      return isfinite(base) ? length.value * base * 0.01f + length.offset : fallback;
    default:
      return fallback;
  }
}

static float margins(const bc_style *s, int axis) {
  return s->margin[axis] + s->margin[axis + 2];
}

static bool fills(const bc_style *s, int cross) {
  return s->align == BC_STRETCH && s->size[cross].unit == BC_AUTO;
}

static bool flexible(const bc_style *s) {
  return s->grow > 0 || s->shrink > 0;
}

static bool content_based(const bc_style *s) {
  return s->basis.unit == BC_AUTO || s->basis.unit == BC_FIT;
}

static bool in_flow(const bc_node *n) {
  return !n->hidden && !n->style.overlay;
}

static bool same(const bc_limits *a, const bc_limits *b) {
  return memcmp(a, b, sizeof *a) == 0;
}

static double clock_now(const bc_tree *t) {
  return t->clock != NULL ? t->clock() : 0;
}

static bool marked(const bc_tree *t, int i) {
  for (; i >= 0; i = t->nodes[i].first) {
    if (t->nodes[i].style.mark) return true;
  }
  return false;
}

static float operand(bc_operand o, const bc_limits *inner) {
  return o == BC_AVAILABLE_HEIGHT ? inner->max[BC_Y] : inner->max[BC_X];
}

static bool compare(float left, bc_op op, float right) {
  switch (op) {
    case BC_LT:
      return left < right;
    case BC_LE:
      return left <= right;
    case BC_EQ:
      return left == right;
    case BC_GE:
      return left >= right;
    default:
      return left > right;
  }
}

static bool holds(const bc_tree *t, const bc_cond *c, const bc_limits *inner) {
  float left;
  switch (c->kind) {
    case BC_COND_NONE:
      return true;
    case BC_COND_MARK:
      return marked(t, c->subject) != c->negate;
    case BC_COND_ENV:
      left = t->env[c->subject];
      break;
    default:
      left = operand(c->left, inner);
      break;
  }
  float right = c->right == BC_CONSTANT ? c->value : operand(c->right, inner) * c->factor;
  return compare(left, c->op, right);
}

static void decide(bc_tree *t, int i, const bc_limits *inner) {
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    t->nodes[k].hidden = !holds(t, &t->nodes[k].style.when, inner);
  }
}

static void compute(bc_tree *t, int i, const bc_limits *limits);

static void measure(bc_tree *t, int i, const bc_limits *limits) {
  bc_node *n = &t->nodes[i];
  n->wanted = *limits;
  if (!n->dirty) {
    for (int k = 0; k < n->nkept; k++) {
      if (same(&n->kept[k].limits, limits)) {
        n->size[BC_X] = n->kept[k].size[BC_X];
        n->size[BC_Y] = n->kept[k].size[BC_Y];
        return;
      }
    }
  }
  compute(t, i, limits);
}

static bc_limits child_limits(const bc_tree *t, int k, int m, float main_lo, float main_hi, const bc_limits *inner) {
  const bc_style *s = &t->nodes[k].style;
  int c = 1 - m;
  bc_limits limits = {{0, 0}, {0, 0}, {inner->base[BC_X], inner->base[BC_Y]}, {0, 0}};
  limits.min[m] = fmaxf(0, main_lo - margins(s, m));
  limits.max[m] = fmaxf(0, main_hi - margins(s, m));
  limits.max[c] = fmaxf(0, inner->max[c] - margins(s, c));
  limits.min[c] = fills(s, c) && inner->min[c] == inner->max[c] ? limits.max[c] : 0;
  return limits;
}

static void measure_child(bc_tree *t, int k, int m, float main_lo, float main_hi, const bc_limits *inner) {
  bc_limits limits = child_limits(t, k, m, main_lo, main_hi, inner);
  measure(t, k, &limits);
}

static void measure_basis(bc_tree *t, int k, int m, float rest, const bc_limits *inner) {
  if (t->nodes[k].style.basis.unit == BC_FIT) {
    measure_child(t, k, m, 0, rest, inner);
    return;
  }
  bc_limits limits = child_limits(t, k, m, 0, INFINITY, inner);
  limits.intrinsic[m] = 1;
  measure(t, k, &limits);
}

static void extend(float content[2], const bc_node *n, int m) {
  int c = 1 - m;
  content[m] += n->size[m] + margins(&n->style, m);
  content[c] = fmaxf(content[c], n->size[c] + margins(&n->style, c));
}

static float size_term(const bc_tree *t, const bc_term *term, const bc_limits *limits) {
  if (term->node == BC_PARENT) return term->prop == BC_P_H ? limits->base[BC_Y] : limits->base[BC_X];
  const bc_node *s = &t->nodes[term->node];
  return term->prop == BC_P_H ? s->size[BC_Y] : s->size[BC_X];
}

static void apply_size_refs(const bc_tree *t, int i, const bc_limits *limits, float fixed[2], float lo[2], float hi[2]) {
  for (int r = t->nodes[i].ref_first; r >= 0; r = t->refs[r].next) {
    const bc_ref_entry *ref = &t->refs[r];
    if (ref->prop > BC_P_MAXH) continue;
    float value = ref->offset;
    for (int k = 0; k < ref->count; k++) value += ref->terms[k].factor * size_term(t, &ref->terms[k], limits);
    switch (ref->prop) {
      case BC_P_W:
        fixed[BC_X] = value;
        break;
      case BC_P_H:
        fixed[BC_Y] = value;
        break;
      case BC_P_MINW:
        lo[BC_X] = value;
        break;
      case BC_P_MAXW:
        hi[BC_X] = value;
        break;
      case BC_P_MINH:
        lo[BC_Y] = value;
        break;
      default:
        hi[BC_Y] = value;
        break;
    }
  }
}

static float fit_scale(bc_tree *t, bc_node *n, float width) {
  bc_metrics whole = t->measure(n->text, INFINITY, BC_UNBOUNDED, 1);
  if (whole.width <= width + 0.01f) return 1;
  int steps = (int)ceilf((1 - width / whole.width) / 0.05f - 0.0001f);
  float scale = (float)(20 - steps) / 20.0f;
  return scale < n->style.fit ? n->style.fit : scale;
}

static void trail(bc_tree *t, int i, float width, float content[2]) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  int r = s->trail;
  const bc_style *rs = &t->nodes[r].style;
  t->nodes[r].trailer_of = i;
  bc_limits limits = {{0, 0}, {fmaxf(0, width - margins(rs, BC_X)), INFINITY}, {width, INFINITY}};
  measure(t, r, &limits);
  const bc_node *rn = &t->nodes[r];
  float tw = rn->size[BC_X] + margins(rs, BC_X), th = rn->size[BC_Y] + margins(rs, BC_Y);
  bool allowed = s->trail_rule == BC_TRAIL_BELOW_IF_RTL ? !n->metrics.rtl : n->metrics.rtl == t->rtl;
  n->trail_after = allowed && n->metrics.last_line_end + s->trail_gap + tw <= width + 0.01f;
  if (n->trail_after) {
    float baseline = rn->text != NULL ? rn->metrics.first_baseline : rn->size[BC_Y];
    content[BC_X] = fmaxf(content[BC_X], n->metrics.last_line_end + s->trail_gap + tw);
    n->trail_y = n->metrics.last_baseline - baseline;
  } else {
    content[BC_X] = fmaxf(content[BC_X], tw);
    content[BC_Y] = n->metrics.height + th;
    n->trail_y = n->metrics.height;
  }
}

static void measure_text(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  float width = inner->max[BC_X];
  bc_mode mode = inner->min[BC_X] == width ? BC_EXACTLY : isfinite(width) ? BC_AT_MOST : BC_UNBOUNDED;
  n->scale = s->fit > 0 && isfinite(width) ? fit_scale(t, n, width) : 1;
  n->metrics = t->measure(n->text, width, mode, n->scale);
  content[BC_X] = s->longest ? fminf(n->metrics.longest_line, n->metrics.width) : n->metrics.width;
  content[BC_Y] = n->metrics.height;
  if (s->trail >= 0) trail(t, i, width, content);
}

static void share_weights(bc_tree *t, int i, int m, float rest, const bc_limits *inner, float content[2]) {
  float weights = 0;
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    const bc_style *ks = &t->nodes[k].style;
    if (in_flow(&t->nodes[k]) && flexible(ks)) weights += ks->grow > 0 ? ks->grow : ks->shrink;
  }
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    const bc_style *ks = &t->nodes[k].style;
    if (!in_flow(&t->nodes[k]) || !flexible(ks)) continue;
    float weight = ks->grow > 0 ? ks->grow : ks->shrink;
    float share = weights > 0 ? fmaxf(rest, 0) * weight / weights : 0;
    measure_child(t, k, m, ks->grow > 0 && isfinite(share) ? share : 0, share, inner);
    extend(content, &t->nodes[k], m);
  }
}

static bool fills_rest(const bc_style *s, int count, float rest) {
  return count == 1 && s->grow > 0 && s->shrink > 0 && isfinite(rest);
}

static void resolve_flex(bc_tree *t, int i, int m, int count, float rest, const bc_limits *inner, float content[2]) {
  bc_item few[BC_ITEMS], *items = count <= BC_ITEMS ? few : malloc((size_t)count * sizeof *items);
  if (items == NULL) {
    t->failed = true;
    return;
  }
  int j = 0;
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    const bc_style *ks = &t->nodes[k].style;
    if (!in_flow(&t->nodes[k]) || !flexible(ks)) continue;
    bc_item *item = &items[j++];
    item->node = k;
    item->outer = margins(ks, m);
    item->lo = resolve(ks->min[m], inner->base[m], 0);
    item->hi = resolve(ks->max[m], inner->base[m], INFINITY);
    item->measured = content_based(ks) && !fills_rest(ks, count, rest);
    if (item->measured) {
      measure_basis(t, k, m, rest, inner);
      item->base = t->nodes[k].size[m];
    } else {
      item->base = resolve(ks->basis, inner->base[m], 0);
    }
    item->hyp = bound(item->base, item->lo, item->hi);
    item->target = fills_rest(ks, count, rest) ? bound(rest - item->outer, item->lo, item->hi) : item->hyp;
  }
  if (isfinite(rest) && !fills_rest(&t->nodes[items[0].node].style, count, rest)) {
    float sum = 0;
    for (j = 0; j < count; j++) sum += items[j].hyp + items[j].outer;
    bool growing = sum < rest;
    for (j = 0; j < count; j++) {
      bc_item *item = &items[j];
      const bc_style *ks = &t->nodes[item->node].style;
      float factor = growing ? ks->grow : ks->shrink;
      item->frozen = factor <= 0 || (growing && item->base > item->hyp) || (!growing && item->base < item->hyp);
      item->target = item->frozen ? item->hyp : item->base;
    }
    for (int round = 0; round <= count; round++) {
      float used = 0, factors = 0;
      bool open = false;
      for (j = 0; j < count; j++) {
        const bc_item *item = &items[j];
        const bc_style *ks = &t->nodes[item->node].style;
        used += (item->frozen ? item->target : item->base) + item->outer;
        if (item->frozen) continue;
        open = true;
        factors += growing ? ks->grow : ks->shrink * item->base;
      }
      if (!open) break;
      float free = rest - used, violation = 0;
      for (j = 0; j < count; j++) {
        bc_item *item = &items[j];
        if (item->frozen) continue;
        const bc_style *ks = &t->nodes[item->node].style;
        float factor = growing ? ks->grow : ks->shrink * item->base;
        item->raw = item->base + (factors > 0 ? free * factor / factors : 0);
        item->target = bound(item->raw, item->lo, item->hi);
        violation += item->target - item->raw;
      }
      for (j = 0; j < count; j++) {
        bc_item *item = &items[j];
        if (item->frozen) continue;
        bool below = item->target > item->raw + 0.0001f, above = item->target < item->raw - 0.0001f;
        if (fabsf(violation) < 0.0001f || (violation > 0 && below) || (violation < 0 && above)) item->frozen = true;
      }
    }
  }
  for (j = 0; j < count; j++) {
    const bc_item *item = &items[j];
    int k = item->node;
    if (!item->measured || fabsf(item->target - t->nodes[k].size[m]) >= 0.01f) {
      measure_child(t, k, m, item->target + item->outer, item->target + item->outer, inner);
    }
    extend(content, &t->nodes[k], m);
  }
  if (items != few) free(items);
}

static void measure_flow(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  const bc_style *s = &t->nodes[i].style;
  int m = s->direction == BC_ROW ? BC_X : BC_Y, c = 1 - m, count = 0, flex = 0;
  bool content_basis = false;
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    const bc_style *ks = &t->nodes[k].style;
    if (!in_flow(&t->nodes[k])) continue;
    count++;
    if (!flexible(ks)) continue;
    flex++;
    content_basis = content_basis || content_based(ks);
  }
  float gaps = count > 1 ? s->gap * (count - 1) : 0, rest = inner->max[m] - gaps;
  content[m] = gaps;
  content[c] = 0;
  for (int pass = 0; pass < 2; pass++) {
    for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
      bc_node *child = &t->nodes[k];
      if (!in_flow(child) || flexible(&child->style) || child->source != (pass == 0)) continue;
      measure_child(t, k, m, 0, rest, inner);
      child = &t->nodes[k];
      rest -= child->size[m] + margins(&child->style, m);
      extend(content, child, m);
    }
  }
  if (flex == 0) return;
  if (content_basis) {
    resolve_flex(t, i, m, flex, rest, inner, content);
  } else {
    share_weights(t, i, m, rest, inner, content);
  }
}

static void measure_wrap(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  const bc_style *s = &t->nodes[i].style;
  float line = 0, cross = 0, width = 0, height = 0;
  int items = 0, lines = 0;
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    if (!in_flow(&t->nodes[k])) continue;
    measure_child(t, k, BC_X, 0, inner->max[BC_X], inner);
    const bc_node *child = &t->nodes[k];
    float w = child->size[BC_X] + margins(&child->style, BC_X), h = child->size[BC_Y] + margins(&child->style, BC_Y);
    if (items > 0 && line + s->gap + w > inner->max[BC_X] + 0.01f) {
      width = fmaxf(width, line);
      height += (lines > 0 ? s->gap : 0) + cross;
      lines++;
      line = cross = 0;
      items = 0;
    }
    line += (items > 0 ? s->gap : 0) + w;
    cross = fmaxf(cross, h);
    items++;
  }
  if (items > 0) {
    width = fmaxf(width, line);
    height += (lines > 0 ? s->gap : 0) + cross;
  }
  content[BC_X] = width;
  content[BC_Y] = height;
}

static int grid_column(const bc_style *grid, const bc_style *item) {
  return item->column < 0 ? 0 : item->column >= grid->ntracks ? grid->ntracks - 1 : item->column;
}

static bool sized_by_content(const bc_style *grid, int column, const bc_limits *inner) {
  bc_track_kind kind = grid->tracks[column].kind;
  return kind == BC_TRACK_MAX || (kind == BC_TRACK_FR && !isfinite(inner->max[BC_X]));
}

static void measure_grid(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  int columns = s->ntracks, rows = 0;
  float *widths = n->columns, used = columns > 1 ? s->gap * (columns - 1) : 0, fractions = 0;
  bc_limits open = {{0, 0}, {INFINITY, INFINITY}, {inner->base[BC_X], inner->base[BC_Y]}};
  for (int c = 0; c < columns; c++) {
    const bc_track *track = &s->tracks[c];
    widths[c] = track->kind == BC_TRACK_POINTS ? track->value : 0;
    if (track->kind == BC_TRACK_POINTS) used += track->value;
    if (track->kind == BC_TRACK_FR) fractions += track->value;
  }
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (!in_flow(&t->nodes[k])) continue;
    const bc_style *ks = &t->nodes[k].style;
    int c = grid_column(s, ks);
    rows = ks->row + 1 > rows ? ks->row + 1 : rows;
    if (!sized_by_content(s, c, inner)) continue;
    measure_child(t, k, BC_X, 0, INFINITY, &open);
    widths[c] = fmaxf(widths[c], t->nodes[k].size[BC_X] + margins(ks, BC_X));
  }
  for (int c = 0; c < columns; c++) {
    if (sized_by_content(s, c, inner)) used += widths[c];
  }
  float rest = inner->max[BC_X] - used;
  for (int c = 0; c < columns; c++) {
    if (s->tracks[c].kind == BC_TRACK_FR && isfinite(inner->max[BC_X])) widths[c] = fmaxf(rest, 0) * s->tracks[c].value / fractions;
  }
  if (rows > n->nrows) {
    float *grown = realloc(n->rows, (size_t)rows * sizeof *grown);
    if (grown == NULL) {
      t->failed = true;
      return;
    }
    n->rows = grown;
  }
  n->nrows = rows;
  for (int r = 0; r < rows; r++) n->rows[r] = 0;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (!in_flow(&t->nodes[k])) continue;
    const bc_style *ks = &t->nodes[k].style;
    int c = grid_column(s, ks), r = ks->row < 0 ? 0 : ks->row;
    if (!sized_by_content(s, c, inner)) measure_child(t, k, BC_X, 0, widths[c], &open);
    n->rows[r] = fmaxf(n->rows[r], t->nodes[k].size[BC_Y] + margins(ks, BC_Y));
  }
  content[BC_X] = columns > 1 ? s->gap * (columns - 1) : 0;
  for (int c = 0; c < columns; c++) content[BC_X] += widths[c];
  content[BC_Y] = rows > 1 ? s->gap * (rows - 1) : 0;
  for (int r = 0; r < rows; r++) content[BC_Y] += n->rows[r];
}

static void measure_alt(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  bc_node *n = &t->nodes[i];
  bc_limits open = *inner;
  open.min[BC_X] = 0;
  open.max[BC_X] = INFINITY;
  int last = -1;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (in_flow(&t->nodes[k])) last = k;
  }
  n->chosen = -1;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (!in_flow(&t->nodes[k])) continue;
    measure_child(t, k, BC_X, 0, INFINITY, &open);
    const bc_node *child = &t->nodes[k];
    bool fits = child->size[BC_X] + margins(&child->style, BC_X) <= inner->max[BC_X] + 0.01f;
    if (!fits && k != last) continue;
    if (!fits) measure_child(t, k, BC_X, 0, inner->max[BC_X], inner);
    n->chosen = k;
    break;
  }
  content[BC_X] = content[BC_Y] = 0;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (in_flow(&t->nodes[k]) && k != n->chosen) t->nodes[k].hidden = true;
  }
  if (n->chosen < 0) return;
  const bc_node *chosen = &t->nodes[n->chosen];
  content[BC_X] = chosen->size[BC_X] + margins(&chosen->style, BC_X);
  content[BC_Y] = chosen->size[BC_Y] + margins(&chosen->style, BC_Y);
}

static int child_slot(const bc_solve *v, int node) {
  for (int j = 0; j < v->count; j++) {
    if (v->children[j] == node) return j;
  }
  return -1;
}

static int expand(const bc_solve *v, int container, const bc_sterm *term, int *vars, double *coefs) {
  if (term->var == BC_V_FREE) {
    vars[0] = v->free0 + term->free;
    coefs[0] = term->coef;
    return 1;
  }
  if (term->node == container) {
    int axis = term->var == BC_V_W || term->var == BC_V_R || term->var == BC_V_CX ? v->cw : term->var == BC_V_L || term->var == BC_V_T ? -1 : v->ch;
    double factor = term->var == BC_V_CX || term->var == BC_V_CY ? 0.5 : 1;
    if (axis < 0) return 0;
    vars[0] = axis;
    coefs[0] = term->coef * factor;
    return 1;
  }
  int j = child_slot(v, term->node);
  if (j < 0) return -1;
  int l = 4 * j, top = 4 * j + 1, w = 4 * j + 2, h = 4 * j + 3;
  switch (term->var) {
    case BC_V_L:
      vars[0] = l;
      coefs[0] = term->coef;
      return 1;
    case BC_V_T:
      vars[0] = top;
      coefs[0] = term->coef;
      return 1;
    case BC_V_W:
      vars[0] = w;
      coefs[0] = term->coef;
      return 1;
    case BC_V_H:
      vars[0] = h;
      coefs[0] = term->coef;
      return 1;
    case BC_V_R:
    case BC_V_CX:
      vars[0] = l;
      vars[1] = w;
      coefs[0] = term->coef;
      coefs[1] = term->coef * (term->var == BC_V_R ? 1 : 0.5);
      return 2;
    default:
      vars[0] = top;
      vars[1] = h;
      coefs[0] = term->coef;
      coefs[1] = term->coef * (term->var == BC_V_B ? 1 : 0.5);
      return 2;
  }
}

static void require(sv_solver *sv, int a, double ca, int b, double cb, double constant, int op, double strength) {
  int vars[2] = {a, b};
  double coefs[2] = {ca, cb};
  sv_add(sv, b < 0 ? 1 : 2, vars, coefs, constant, op, strength);
}

static void build_solve(bc_tree *t, int i) {
  bc_node *n = &t->nodes[i];
  bc_solve *v = calloc(1, sizeof *v);
  if (v == NULL) {
    t->failed = true;
    return;
  }
  n->solve = v;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) v->count += !t->nodes[k].style.overlay;
  v->children = malloc((size_t)(v->count > 0 ? v->count : 1) * sizeof *v->children);
  v->sv = sv_new(4 * v->count + 6 + n->nfree);
  if (v->children == NULL || v->sv == NULL) {
    t->failed = true;
    return;
  }
  int j = 0;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    if (!t->nodes[k].style.overlay) v->children[j++] = k;
  }
  sv_solver *sv = v->sv;
  for (j = 0; j < 4 * v->count; j++) sv_var(sv);
  v->cw = sv_var(sv);
  v->ch = sv_var(sv);
  v->minw = sv_var(sv);
  v->maxw = sv_var(sv);
  v->minh = sv_var(sv);
  v->maxh = sv_var(sv);
  v->free0 = v->maxh + 1;
  for (j = 0; j < n->nfree; j++) sv_var(sv);
  for (j = 0; j < v->count; j++) {
    int l = 4 * j, top = l + 1, w = l + 2, h = l + 3;
    require(sv, l, 1, -1, 0, 0, 1, SV_REQUIRED);
    require(sv, top, 1, -1, 0, 0, 1, SV_REQUIRED);
    int right[3] = {l, w, v->cw}, bottom[3] = {top, h, v->ch};
    double coefs[3] = {1, 1, -1};
    sv_add(sv, 3, right, coefs, 0, -1, SV_REQUIRED);
    sv_add(sv, 3, bottom, coefs, 0, -1, SV_REQUIRED);
    require(sv, l, 1, -1, 0, 0, 0, SV_WEAK);
    require(sv, top, 1, -1, 0, 0, 0, SV_WEAK);
    const bc_style *cs = &t->nodes[v->children[j]].style;
    sv_edit(sv, w, cs->size[BC_X].unit == BC_AUTO ? SV_NATURAL : SV_STRONG);
    sv_edit(sv, h, cs->size[BC_Y].unit == BC_AUTO ? SV_NATURAL : SV_STRONG);
  }
  require(sv, v->cw, 1, v->maxw, -1, 0, -1, SV_REQUIRED);
  require(sv, v->ch, 1, v->maxh, -1, 0, -1, SV_REQUIRED);
  require(sv, v->cw, 1, v->minw, -1, 0, 1, SV_REQUIRED);
  require(sv, v->ch, 1, v->minh, -1, 0, 1, SV_REQUIRED);
  require(sv, v->cw, 1, -1, 0, 0, 0, SV_WEAK);
  require(sv, v->ch, 1, -1, 0, 0, 0, SV_WEAK);
  for (j = 0; j < n->nfree; j++) require(sv, v->free0 + j, 1, -1, 0, 0, 0, SV_WEAK);
  sv_edit(sv, v->minw, SV_STRONG);
  sv_edit(sv, v->maxw, SV_STRONG);
  sv_edit(sv, v->minh, SV_STRONG);
  sv_edit(sv, v->maxh, SV_STRONG);
  for (int r = 0; r < t->nrels; r++) {
    const bc_rel *rel = &t->rels[r];
    if (rel->container != i) continue;
    int vars[2 * BC_STERMS], count = 0;
    double coefs[2 * BC_STERMS];
    bool valid = true;
    for (int k = 0; k < rel->count && valid; k++) {
      int added = expand(v, i, &rel->terms[k], vars + count, coefs + count);
      valid = added >= 0;
      count += added > 0 ? added : 0;
    }
    if (!valid || sv_add(sv, count, vars, coefs, rel->constant, rel->op, rel->strength) != 0) t->stats.refused++;
  }
}

static void measure_solve(bc_tree *t, int i, const bc_limits *inner, float content[2]) {
  double started = clock_now(t), spent = 0;
  if (t->nodes[i].solve == NULL) build_solve(t, i);
  spent += clock_now(t) - started;
  bc_solve *v = t->nodes[i].solve;
  content[BC_X] = content[BC_Y] = 0;
  if (v == NULL || v->sv == NULL || v->children == NULL) return;
  bc_limits open = {{0, 0}, {INFINITY, INFINITY}, {inner->base[BC_X], inner->base[BC_Y]}};
  for (int j = 0; j < v->count; j++) {
    int k = v->children[j];
    measure(t, k, &open);
    started = clock_now(t);
    sv_suggest(v->sv, 4 * j + 2, t->nodes[k].size[BC_X]);
    sv_suggest(v->sv, 4 * j + 3, t->nodes[k].size[BC_Y]);
    spent += clock_now(t) - started;
  }
  started = clock_now(t);
  sv_suggest(v->sv, v->minw, inner->min[BC_X]);
  sv_suggest(v->sv, v->maxw, isfinite(inner->max[BC_X]) ? inner->max[BC_X] : BC_FAR);
  sv_suggest(v->sv, v->minh, inner->min[BC_Y]);
  sv_suggest(v->sv, v->maxh, isfinite(inner->max[BC_Y]) ? inner->max[BC_Y] : BC_FAR);
  sv_update(v->sv);
  spent += clock_now(t) - started;
  bool changed = false;
  for (int j = 0; j < v->count; j++) {
    int k = v->children[j];
    float width = (float)sv_value(v->sv, 4 * j + 2);
    if (fabsf(width - t->nodes[k].size[BC_X]) < 0.01f) continue;
    bc_limits exact = {{width, 0}, {width, INFINITY}, {inner->base[BC_X], inner->base[BC_Y]}};
    measure(t, k, &exact);
    started = clock_now(t);
    sv_suggest(v->sv, 4 * j + 2, width);
    sv_suggest(v->sv, 4 * j + 3, t->nodes[k].size[BC_Y]);
    spent += clock_now(t) - started;
    changed = true;
  }
  if (changed) {
    started = clock_now(t);
    sv_update(v->sv);
    spent += clock_now(t) - started;
  }
  t->stats.solves += changed ? 2 : 1;
  t->stats.solver_us += spent;
  for (int j = 0; j < v->count; j++) {
    bc_node *child = &t->nodes[v->children[j]];
    for (int q = 0; q < 4; q++) child->solved[q] = (float)sv_value(v->sv, 4 * j + q);
  }
  content[BC_X] = (float)sv_value(v->sv, v->cw);
  content[BC_Y] = (float)sv_value(v->sv, v->ch);
}

static void keep(bc_node *n, const bc_limits *limits) {
  bc_kept *k = &n->kept[n->ring];
  k->limits = *limits;
  k->size[BC_X] = n->size[BC_X];
  k->size[BC_Y] = n->size[BC_Y];
  n->ring = (n->ring + 1) % BC_KEPT;
  if (n->nkept < BC_KEPT) n->nkept++;
}

static void compute(bc_tree *t, int i, const bc_limits *limits) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  t->stats.computed++;
  if (n->dirty) n->nkept = n->ring = 0;
  n->limits = *limits;
  n->wanted = *limits;
  n->dirty = false;
  n->fresh = true;
  float fixed[2], lo[2], hi[2];
  for (int a = 0; a < 2; a++) {
    lo[a] = resolve(s->min[a], limits->base[a], 0);
    hi[a] = resolve(s->max[a], limits->base[a], INFINITY);
    fixed[a] = resolve(s->size[a], limits->base[a], NAN);
  }
  apply_size_refs(t, i, limits, fixed, lo, hi);
  for (int a = 0; a < 2; a++) {
    if (limits->intrinsic[a]) {
      lo[a] = 0;
      hi[a] = INFINITY;
    }
    n->lo[a] = bound(isnan(fixed[a]) ? limits->min[a] : fixed[a], lo[a], hi[a]);
    n->hi[a] = isnan(fixed[a]) ? bound(limits->max[a], lo[a], hi[a]) : n->lo[a];
  }
  float ratio = s->ratio > 0 && s->ratio_max > 0 ? fmaxf(s->ratio, 1 / s->ratio_max) : s->ratio;
  if (ratio > 0) {
    if (n->lo[BC_X] < n->hi[BC_X] && n->lo[BC_Y] == n->hi[BC_Y]) {
      n->lo[BC_X] = n->hi[BC_X] = bound(n->hi[BC_Y] * ratio, n->lo[BC_X], n->hi[BC_X]);
    } else if (isfinite(n->hi[BC_X])) {
      n->lo[BC_X] = n->hi[BC_X];
      n->lo[BC_Y] = n->hi[BC_Y] = bound(n->hi[BC_X] / ratio, n->lo[BC_Y], n->hi[BC_Y]);
    }
  }
  float pad[2], content[2] = {0, 0};
  bc_limits inner = {{0, 0}, {0, 0}, {0, 0}, {0, 0}};
  for (int a = 0; a < 2; a++) {
    pad[a] = s->padding[a] + s->padding[a + 2];
    inner.min[a] = fmaxf(0, n->lo[a] - pad[a]);
    inner.max[a] = inner.base[a] = fmaxf(0, n->hi[a] - pad[a]);
  }
  if (n->text != NULL) {
    measure_text(t, i, &inner, content);
  } else {
    decide(t, i, &inner);
    switch (s->kind) {
      case BC_GRID:
        measure_grid(t, i, &inner, content);
        break;
      case BC_ALT:
        measure_alt(t, i, &inner, content);
        break;
      case BC_SOLVE:
        measure_solve(t, i, &inner, content);
        break;
      default:
        if (s->wrap) {
          measure_wrap(t, i, &inner, content);
        } else {
          measure_flow(t, i, &inner, content);
        }
        break;
    }
  }
  n = &t->nodes[i];
  for (int a = 0; a < 2; a++) n->size[a] = bound(content[a] + pad[a], n->lo[a], n->hi[a]);
  keep(n, limits);
}

static void place(bc_tree *t, int i, float width, float height);

static float inset_position(const bc_style *s, int a, float container, float size) {
  float lead = resolve(s->inset[a], container, NAN), trail_inset = resolve(s->inset[a + 2], container, NAN);
  if (!isnan(lead)) return lead + s->margin[a];
  if (!isnan(trail_inset)) return container - trail_inset - s->margin[a + 2] - size;
  return s->margin[a];
}

static float place_term(const bc_tree *t, const bc_term *term, int container) {
  const bc_node *c = &t->nodes[container];
  if (term->node == BC_PARENT) return term->prop == BC_P_H ? c->final[BC_Y] : c->final[BC_X];
  const bc_node *s = &t->nodes[term->node];
  float x = 0, y = 0;
  for (int k = term->node; k >= 0 && k != container; k = t->nodes[k].parent) {
    x += t->nodes[k].pos[BC_X];
    y += t->nodes[k].pos[BC_Y];
  }
  switch (term->prop) {
    case BC_P_H:
    case BC_P_MINH:
    case BC_P_MAXH:
      return s->final[BC_Y];
    case BC_P_X:
      return x;
    case BC_P_Y:
      return y;
    case BC_P_R:
      return x + s->final[BC_X];
    case BC_P_B:
      return y + s->final[BC_Y];
    case BC_P_CX:
      return x + s->final[BC_X] / 2;
    case BC_P_CY:
      return y + s->final[BC_Y] / 2;
    case BC_P_BL:
      return y + s->metrics.last_baseline;
    default:
      return s->final[BC_X];
  }
}

static void apply_position_refs(bc_tree *t, int k, int container) {
  bc_node *n = &t->nodes[k];
  for (int r = n->ref_first; r >= 0; r = t->refs[r].next) {
    const bc_ref_entry *ref = &t->refs[r];
    if (ref->prop < BC_P_X) continue;
    float value = ref->offset;
    for (int q = 0; q < ref->count; q++) value += ref->terms[q].factor * place_term(t, &ref->terms[q], container);
    switch (ref->prop) {
      case BC_P_X:
        n->pos[BC_X] = value;
        break;
      case BC_P_R:
        n->pos[BC_X] = value - n->size[BC_X];
        break;
      case BC_P_CX:
        n->pos[BC_X] = value - n->size[BC_X] / 2;
        break;
      case BC_P_Y:
        n->pos[BC_Y] = value;
        break;
      case BC_P_B:
        n->pos[BC_Y] = value - n->size[BC_Y];
        break;
      case BC_P_CY:
        n->pos[BC_Y] = value - n->size[BC_Y] / 2;
        break;
      default:
        n->pos[BC_Y] = value - (n->text != NULL ? n->metrics.last_baseline : n->size[BC_Y]);
        break;
    }
  }
}

static void place_overlay(bc_tree *t, int k, int container) {
  const float *outer = t->nodes[container].final;
  const bc_style *s = &t->nodes[k].style;
  bc_limits limits = {{0, 0}, {0, 0}, {0, 0}, {0, 0}};
  for (int a = 0; a < 2; a++) {
    limits.min[a] = 0;
    limits.max[a] = fmaxf(0, outer[a] - margins(s, a));
    limits.base[a] = outer[a];
  }
  measure(t, k, &limits);
  bc_node *child = &t->nodes[k];
  for (int a = 0; a < 2; a++) child->pos[a] = inset_position(s, a, outer[a], child->size[a]);
  apply_position_refs(t, k, container);
  place(t, k, child->size[BC_X], child->size[BC_Y]);
}

static void place_trailer(bc_tree *t, int r) {
  bc_node *rn = &t->nodes[r];
  const bc_node *tx = &t->nodes[rn->trailer_of];
  float tw = rn->size[BC_X] + margins(&rn->style, BC_X), x;
  if (tx->trail_after) {
    float end = tx->metrics.last_line_end + tx->style.trail_gap;
    x = tx->metrics.rtl == t->rtl ? tx->pos[BC_X] + end : tx->pos[BC_X] + tx->final[BC_X] - end - tw;
  } else {
    x = tx->pos[BC_X] + tx->final[BC_X] - tw;
  }
  rn->pos[BC_X] = x + rn->style.margin[BC_START];
  rn->pos[BC_Y] = tx->pos[BC_Y] + tx->trail_y + rn->style.margin[BC_TOP];
  place(t, r, rn->size[BC_X], rn->size[BC_Y]);
}

static void place_overlays(bc_tree *t, int i) {
  for (int k = t->nodes[i].first; k >= 0; k = t->nodes[k].next) {
    const bc_node *child = &t->nodes[k];
    if (!child->style.overlay || child->hidden || child->style.anchor >= 0) continue;
    if (child->trailer_of >= 0) {
      place_trailer(t, k);
    } else {
      place_overlay(t, k, i);
    }
  }
}

static void place_flow(bc_tree *t, int i) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  int m = s->direction == BC_ROW ? BC_X : BC_Y, c = 1 - m, count = 0;
  float inner[2] = {n->final[BC_X] - s->padding[BC_START] - s->padding[BC_END], n->final[BC_Y] - s->padding[BC_TOP] - s->padding[BC_BOTTOM]};
  float free = inner[m];
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    const bc_node *child = &t->nodes[k];
    if (!in_flow(child)) continue;
    count++;
    free -= child->size[m] + margins(&child->style, m);
  }
  free -= count > 1 ? s->gap * (count - 1) : 0;
  float pos = s->padding[m], step = s->gap;
  if (s->pack == BC_PACK_CENTER) pos += free / 2;
  if (s->pack == BC_PACK_END) pos += free;
  if (s->pack == BC_PACK_BETWEEN && count > 1 && free > 0) step += free / (count - 1);
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    bc_node *child = &t->nodes[k];
    if (!in_flow(child)) continue;
    const bc_style *cs = &child->style;
    float size[2];
    size[m] = child->size[m];
    size[c] = fills(cs, c) ? bound(inner[c] - margins(cs, c), child->lo[c], child->hi[c]) : child->size[c];
    float space = inner[c] - margins(cs, c) - size[c];
    child->pos[c] = s->padding[c] + cs->margin[c] + (cs->align == BC_ALIGN_CENTER ? space / 2 : cs->align == BC_ALIGN_END ? space : 0);
    child->pos[m] = pos + cs->margin[m];
    pos += margins(cs, m) + size[m] + step;
    place(t, k, size[BC_X], size[BC_Y]);
  }
}

static void place_wrap(bc_tree *t, int i) {
  const bc_style *s = &t->nodes[i].style;
  float avail = t->nodes[i].final[BC_X] - s->padding[BC_START] - s->padding[BC_END], y = s->padding[BC_TOP];
  int k = t->nodes[i].first;
  while (k >= 0) {
    float line = 0, cross = 0;
    int items = 0, end = k;
    for (; end >= 0; end = t->nodes[end].next) {
      const bc_node *child = &t->nodes[end];
      if (!in_flow(child)) continue;
      float w = child->size[BC_X] + margins(&child->style, BC_X);
      if (items > 0 && line + s->gap + w > avail + 0.01f) break;
      line += (items > 0 ? s->gap : 0) + w;
      cross = fmaxf(cross, child->size[BC_Y] + margins(&child->style, BC_Y));
      items++;
    }
    float x = s->padding[BC_START];
    for (int j = k; j != end; j = t->nodes[j].next) {
      bc_node *child = &t->nodes[j];
      if (!in_flow(child)) continue;
      const bc_style *cs = &child->style;
      float h = fills(cs, BC_Y) ? bound(cross - margins(cs, BC_Y), child->lo[BC_Y], child->hi[BC_Y]) : child->size[BC_Y];
      child->pos[BC_X] = x + cs->margin[BC_START];
      child->pos[BC_Y] = y + cs->margin[BC_TOP];
      x += child->size[BC_X] + margins(cs, BC_X) + s->gap;
      place(t, j, child->size[BC_X], h);
    }
    y += cross + s->gap;
    k = end;
  }
}

static void place_grid(bc_tree *t, int i) {
  bc_node *n = &t->nodes[i];
  const bc_style *s = &n->style;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) {
    bc_node *child = &t->nodes[k];
    if (!in_flow(child)) continue;
    const bc_style *cs = &child->style;
    int c = grid_column(s, cs), r = cs->row < 0 ? 0 : cs->row;
    float x = s->padding[BC_START], y = s->padding[BC_TOP];
    for (int q = 0; q < c; q++) x += n->columns[q] + s->gap;
    for (int q = 0; q < r && q < n->nrows; q++) y += n->rows[q] + s->gap;
    float cell_h = r < n->nrows ? n->rows[r] : child->size[BC_Y];
    float w = cs->size[BC_X].unit == BC_AUTO ? bound(n->columns[c] - margins(cs, BC_X), child->lo[BC_X], child->hi[BC_X]) : child->size[BC_X];
    float h = fills(cs, BC_Y) ? bound(cell_h - margins(cs, BC_Y), child->lo[BC_Y], child->hi[BC_Y]) : child->size[BC_Y];
    float space = cell_h - margins(cs, BC_Y) - h;
    child->pos[BC_X] = x + cs->margin[BC_START];
    child->pos[BC_Y] = y + cs->margin[BC_TOP] + (cs->align == BC_ALIGN_CENTER ? space / 2 : cs->align == BC_ALIGN_END ? space : 0);
    place(t, k, w, h);
  }
}

static void place_alt(bc_tree *t, int i) {
  bc_node *n = &t->nodes[i];
  if (n->chosen < 0) return;
  const bc_style *s = &n->style;
  bc_node *child = &t->nodes[n->chosen];
  const bc_style *cs = &child->style;
  float inner = n->final[BC_X] - s->padding[BC_START] - s->padding[BC_END];
  float w = fills(cs, BC_X) ? bound(inner - margins(cs, BC_X), child->lo[BC_X], child->hi[BC_X]) : child->size[BC_X];
  child->pos[BC_X] = s->padding[BC_START] + cs->margin[BC_START];
  child->pos[BC_Y] = s->padding[BC_TOP] + cs->margin[BC_TOP];
  place(t, n->chosen, w, child->size[BC_Y]);
}

static void place_solve(bc_tree *t, int i) {
  bc_node *n = &t->nodes[i];
  const bc_solve *v = n->solve;
  if (v == NULL || v->children == NULL) return;
  for (int j = 0; j < v->count; j++) {
    int k = v->children[j];
    bc_node *child = &t->nodes[k];
    if (child->hidden) continue;
    child->pos[BC_X] = n->style.padding[BC_START] + child->solved[0];
    child->pos[BC_Y] = n->style.padding[BC_TOP] + child->solved[1];
    place(t, k, child->solved[2], child->solved[3]);
  }
}

static bool has_fr(const bc_style *s) {
  for (int c = 0; c < s->ntracks; c++) {
    if (s->tracks[c].kind == BC_TRACK_FR) return true;
  }
  return false;
}

static bool needs_final_measure(const bc_node *n, float width, float height) {
  bool wider = fabsf(width - n->size[BC_X]) >= 0.01f, taller = fabsf(height - n->size[BC_Y]) >= 0.01f;
  if (n->style.kind == BC_SOLVE) return wider || taller;
  return n->style.kind == BC_GRID && wider && has_fr(&n->style);
}

static void place(bc_tree *t, int i, float width, float height) {
  bc_node *n = &t->nodes[i];
  if (needs_final_measure(n, width, height)) {
    bc_limits exact = {{width, height}, {width, height}, {n->wanted.base[BC_X], n->wanted.base[BC_Y]}};
    if (!same(&n->limits, &exact)) compute(t, i, &exact);
  } else if (!same(&n->limits, &n->wanted)) {
    compute(t, i, &n->wanted);
  }
  n = &t->nodes[i];
  if (!n->fresh && n->final[BC_X] == width && n->final[BC_Y] == height) return;
  n->fresh = false;
  n->final[BC_X] = width;
  n->final[BC_Y] = height;
  if (n->text != NULL) return;
  switch (n->style.kind) {
    case BC_GRID:
      place_grid(t, i);
      break;
    case BC_ALT:
      place_alt(t, i);
      break;
    case BC_SOLVE:
      place_solve(t, i);
      break;
    default:
      if (n->style.wrap) {
        place_wrap(t, i);
      } else {
        place_flow(t, i);
      }
      break;
  }
  place_overlays(t, i);
}

static void absolute(const bc_tree *t, int k, float out[2]) {
  out[BC_X] = out[BC_Y] = 0;
  for (; k >= 0; k = t->nodes[k].parent) {
    out[BC_X] += t->nodes[k].pos[BC_X];
    out[BC_Y] += t->nodes[k].pos[BC_Y];
  }
}

static bool shown_in(const bc_tree *t, int k, int root) {
  for (; t->nodes[k].parent >= 0; k = t->nodes[k].parent) {
    if (t->nodes[k].hidden) return false;
  }
  return k == root && !t->nodes[k].hidden;
}

static void place_anchored(bc_tree *t, int root) {
  float width = t->nodes[root].final[BC_X], height = t->nodes[root].final[BC_Y];
  for (int k = 0; k < t->count; k++) {
    const bc_style *s = &t->nodes[k].style;
    if (k == root || t->nodes[k].removed || s->anchor < 0 || !shown_in(t, k, root)) continue;
    const bc_node *a = &t->nodes[s->anchor];
    float at[2], parent[2], size[2] = {a->final[BC_X], a->final[BC_Y]};
    absolute(t, s->anchor, at);
    if (s->range_from >= 0 && a->text != NULL) {
      bc_frame r = t->range(a->text, a->final[BC_X], a->scale, s->range_from, s->range_to);
      at[BC_X] += a->metrics.rtl == t->rtl ? r.x : a->final[BC_X] - r.x - r.width;
      at[BC_Y] += r.y;
      size[BC_X] = r.width;
      size[BC_Y] = r.height;
    }
    float space = s->anchor_y == BC_ABOVE ? at[BC_Y] : s->anchor_y == BC_BELOW ? height - at[BC_Y] - size[BC_Y] : height;
    bc_limits limits = {{0, 0}, {fmaxf(0, width - margins(s, BC_X)), fmaxf(0, space - margins(s, BC_Y))}, {width, height}};
    measure(t, k, &limits);
    bc_node *n = &t->nodes[k];
    float w = n->size[BC_X], h = n->size[BC_Y];
    float x = s->anchor_x == BC_ALIGN_END ? at[BC_X] + size[BC_X] - w : s->anchor_x == BC_ALIGN_CENTER ? at[BC_X] + (size[BC_X] - w) / 2 : at[BC_X];
    bool above = s->anchor_y == BC_ABOVE || (s->anchor_y == BC_EITHER && at[BC_Y] - h >= 0);
    float y = above ? at[BC_Y] - h : at[BC_Y] + size[BC_Y];
    if (s->clamp) {
      x = bound(x, 0, fmaxf(0, width - w));
      y = bound(y, 0, fmaxf(0, height - h));
    }
    absolute(t, n->parent, parent);
    n->pos[BC_X] = x - parent[BC_X];
    n->pos[BC_Y] = y - parent[BC_Y];
    n->fresh = true;
    place(t, k, w, h);
  }
}

static double grid(double value, bool up, bool down) {
  double whole = floor(value), fraction = value - whole;
  if (fraction < 0.0001) return whole;
  if (fraction > 0.9999 || up) return whole + 1;
  if (down) return whole;
  return whole + (fraction - 0.5 > -0.0001 ? 1 : 0);
}

static float grid_size(double start, double size, bool text) {
  if (text && fabs(round(size) - size) < 0.0001) return (float)round(size);
  return (float)(grid(start + size, text, false) - grid(start, false, text));
}

static void note_changed(bc_tree *t, int i) {
  if (t->nchanged == t->cap_changed) {
    int capacity = t->cap_changed > 0 ? 2 * t->cap_changed : 64;
    int *changed = realloc(t->changed, (size_t)capacity * sizeof *changed);
    if (changed == NULL) {
      t->failed = true;
      return;
    }
    t->changed = changed;
    t->cap_changed = capacity;
  }
  t->changed[t->nchanged++] = i;
}

static void finish(bc_tree *t, int i, double left, double top, float parent_width, bool rtl, bool hidden) {
  bc_node *n = &t->nodes[i];
  bool text = n->text != NULL, was_hidden = n->hidden_out;
  bc_frame was = n->frame;
  double scale = t->point_scale;
  n->hidden_out = hidden || n->hidden;
  float x = rtl ? parent_width - n->pos[BC_X] - n->final[BC_X] : n->pos[BC_X];
  double absolute_x = left + x, absolute_y = top + n->pos[BC_Y];
  n->frame.x = (float)(grid(x * scale, false, text) / scale);
  n->frame.y = (float)(grid(n->pos[BC_Y] * scale, false, text) / scale);
  n->frame.width = (float)(grid_size(absolute_x * scale, n->final[BC_X] * scale, text) / scale);
  n->frame.height = (float)(grid_size(absolute_y * scale, n->final[BC_Y] * scale, text) / scale);
  if (!n->framed || was_hidden != n->hidden_out || memcmp(&was, &n->frame, sizeof was) != 0) note_changed(t, i);
  n->framed = true;
  for (int k = n->first; k >= 0; k = t->nodes[k].next) finish(t, k, absolute_x, absolute_y, n->final[BC_X], rtl, n->hidden_out);
}

bc_style bc_default_style(void) {
  bc_style s;
  memset(&s, 0, sizeof s);
  s.trail = -1;
  s.anchor = -1;
  s.range_from = -1;
  s.range_to = -1;
  s.row = 0;
  s.column = 0;
  s.anchor_x = BC_ALIGN_START;
  s.anchor_y = BC_ABOVE;
  return s;
}

bc_tree *bc_new(bc_measure measure, bc_range range, int capacity) {
  bc_tree *t = calloc(1, sizeof *t);
  if (t == NULL) return NULL;
  t->measure = measure;
  t->range = range;
  t->nodes = capacity > 0 ? malloc((size_t)capacity * sizeof *t->nodes) : NULL;
  t->capacity = t->nodes != NULL ? capacity : 0;
  t->free_node = t->free_ref = -1;
  t->point_scale = 1;
  return t;
}

static void free_parts(bc_node *n) {
  free(n->columns);
  free(n->rows);
  if (n->solve != NULL) {
    sv_free(n->solve->sv);
    free(n->solve->children);
    free(n->solve);
  }
  n->columns = n->rows = NULL;
  n->solve = NULL;
}

void bc_free(bc_tree *t) {
  for (int i = 0; i < t->count; i++) free_parts(&t->nodes[i]);
  free(t->nodes);
  free(t->refs);
  free(t->rels);
  free(t->changed);
  free(t);
}

void bc_set_point_scale(bc_tree *t, float scale) {
  t->point_scale = scale;
  for (int i = 0; i < t->count; i++) t->nodes[i].framed = false;
}

void bc_set_clock(bc_tree *t, bc_clock clock) {
  t->clock = clock;
}

void bc_set_env(bc_tree *t, int index, float value) {
  if (index >= 0 && index < BC_ENV) t->env[index] = value;
}

static void link_child(bc_tree *t, int parent, int i) {
  bc_node *p = &t->nodes[parent];
  t->nodes[i].parent = parent;
  t->nodes[i].next = -1;
  if (p->last >= 0) {
    t->nodes[p->last].next = i;
  } else {
    p->first = i;
  }
  p->last = i;
}

static void unlink_child(bc_tree *t, int i) {
  int parent = t->nodes[i].parent, prev = -1;
  bc_node *p = &t->nodes[parent];
  for (int k = p->first; k != i; k = t->nodes[k].next) prev = k;
  if (prev >= 0) {
    t->nodes[prev].next = t->nodes[i].next;
  } else {
    p->first = t->nodes[i].next;
  }
  if (p->last == i) p->last = prev;
  t->nodes[i].parent = t->nodes[i].next = -1;
  bc_dirty(t, parent);
}

int bc_add(bc_tree *t, int parent, const bc_style *style, void *text) {
  int i = t->free_node;
  if (i >= 0) {
    t->free_node = t->nodes[i].next;
  } else {
    if (t->count == t->capacity) {
      int capacity = t->capacity > 0 ? 2 * t->capacity : 64;
      bc_node *nodes = realloc(t->nodes, (size_t)capacity * sizeof *nodes);
      if (nodes == NULL) return -1;
      t->nodes = nodes;
      t->capacity = capacity;
    }
    i = t->count++;
  }
  bc_node *n = &t->nodes[i];
  memset(n, 0, sizeof *n);
  n->style = *style;
  n->text = text;
  n->parent = parent;
  n->first = n->last = n->next = -1;
  n->ref_first = n->trailer_of = n->chosen = -1;
  n->dirty = true;
  n->scale = 1;
  if (style->kind == BC_GRID && style->ntracks > 0) {
    n->columns = calloc((size_t)style->ntracks, sizeof *n->columns);
    if (n->columns == NULL) {
      n->removed = true;
      n->next = t->free_node;
      t->free_node = i;
      return -1;
    }
  }
  if (parent >= 0) link_child(t, parent, i);
  if (style->trail >= 0) t->trails = t->stale = true;
  return i;
}

static bool reaches(const bc_tree *t, int from, int to, bool *seen) {
  if (from == to) return true;
  if (seen[from]) return false;
  seen[from] = true;
  for (int r = 0; r < t->nrefs; r++) {
    const bc_ref_entry *ref = &t->refs[r];
    if (ref->target < 0) continue;
    for (int k = 0; k < ref->count; k++) {
      if (ref->terms[k].node == from && reaches(t, ref->target, to, seen)) return true;
    }
  }
  return false;
}

static bc_result acyclic(const bc_tree *t, int target, const bc_term *terms, int count) {
  bool *seen = calloc((size_t)t->count, sizeof *seen);
  if (seen == NULL) return BC_FAILED;
  bool cycle = false;
  for (int k = 0; k < count && !cycle; k++) {
    if (terms[k].node < 0) continue;
    memset(seen, 0, (size_t)t->count * sizeof *seen);
    cycle = reaches(t, target, terms[k].node, seen);
  }
  free(seen);
  return cycle ? BC_CYCLE : BC_OK;
}

bc_result bc_ref(bc_tree *t, int target, bc_prop prop, const bc_term *terms, int count, float offset) {
  if (count > BC_TERMS || target < 0 || target >= t->count) return BC_FAILED;
  for (int k = 0; k < count; k++) {
    if (terms[k].node != BC_PARENT && (terms[k].node < 0 || terms[k].node >= t->count)) return BC_FAILED;
  }
  bc_result graph = acyclic(t, target, terms, count);
  if (graph != BC_OK) return graph;
  int r = t->nodes[target].ref_first;
  while (r >= 0 && t->refs[r].prop != prop) r = t->refs[r].next;
  if (r < 0) {
    r = t->free_ref;
    if (r >= 0) {
      t->free_ref = t->refs[r].next;
    } else {
      if (t->nrefs == t->cap_refs) {
        int capacity = t->cap_refs > 0 ? 2 * t->cap_refs : 8;
        bc_ref_entry *refs = realloc(t->refs, (size_t)capacity * sizeof *refs);
        if (refs == NULL) return BC_FAILED;
        t->refs = refs;
        t->cap_refs = capacity;
      }
      r = t->nrefs++;
    }
    t->refs[r].next = t->nodes[target].ref_first;
    t->nodes[target].ref_first = r;
  }
  bc_ref_entry *ref = &t->refs[r];
  ref->target = target;
  ref->prop = prop;
  ref->count = count;
  ref->offset = offset;
  ref->lost = false;
  memcpy(ref->terms, terms, (size_t)count * sizeof *terms);
  bc_dirty(t, target);
  for (int k = 0; k < count; k++) {
    if (terms[k].node >= 0) bc_dirty(t, terms[k].node);
  }
  t->stale = true;
  return BC_OK;
}

int bc_relation(bc_tree *t, int container, const bc_sterm *terms, int count, double constant, int op, double strength) {
  if (count > BC_STERMS) return -1;
  if (t->nrels == t->cap_rels) {
    int capacity = t->cap_rels > 0 ? 2 * t->cap_rels : 8;
    bc_rel *rels = realloc(t->rels, (size_t)capacity * sizeof *rels);
    if (rels == NULL) return -1;
    t->rels = rels;
    t->cap_rels = capacity;
  }
  bc_rel *rel = &t->rels[t->nrels++];
  rel->container = container;
  rel->count = count;
  rel->constant = constant;
  rel->op = op;
  rel->strength = strength;
  memcpy(rel->terms, terms, (size_t)count * sizeof *terms);
  return 0;
}

int bc_free_vars(bc_tree *t, int container, int count) {
  if (container < 0 || container >= t->count) return -1;
  t->nodes[container].nfree = count;
  return 0;
}

void bc_trail(bc_tree *t, int text, int trailer, bc_trail_rule rule) {
  bc_node *n = &t->nodes[text];
  if (n->style.trail >= 0 && t->nodes[n->style.trail].trailer_of == text) t->nodes[n->style.trail].trailer_of = -1;
  n->style.trail = trailer;
  n->style.trail_rule = rule;
  if (trailer >= 0) t->nodes[trailer].trailer_of = text;
  bc_dirty(t, text);
  t->trails = t->stale = true;
}

bc_style bc_style_of(const bc_tree *t, int node) {
  return t->nodes[node].style;
}

void bc_set_style(bc_tree *t, int node, const bc_style *style) {
  t->nodes[node].style = *style;
  bc_dirty(t, node);
  t->stale = true;
}

void bc_set_children(bc_tree *t, int parent, const int *children, int count) {
  bc_node *p = &t->nodes[parent];
  for (int k = p->first, next; k >= 0; k = next) {
    next = t->nodes[k].next;
    t->nodes[k].parent = t->nodes[k].next = -1;
  }
  p->first = p->last = -1;
  for (int j = 0; j < count; j++) {
    if (t->nodes[children[j]].parent >= 0) unlink_child(t, children[j]);
    link_child(t, parent, children[j]);
  }
  bc_dirty(t, parent);
  t->stale = true;
}

static void release(bc_tree *t, int i) {
  for (int k = t->nodes[i].first, next; k >= 0; k = next) {
    next = t->nodes[k].next;
    release(t, k);
  }
  bc_node *n = &t->nodes[i];
  int trailer = n->style.trail;
  if (n->text != NULL && trailer >= 0 && !t->nodes[trailer].removed && t->nodes[trailer].trailer_of == i) t->nodes[trailer].trailer_of = -1;
  if (n->trailer_of >= 0 && !t->nodes[n->trailer_of].removed && t->nodes[n->trailer_of].style.trail == i) t->nodes[n->trailer_of].style.trail = BC_LOST;
  for (int r = n->ref_first, next; r >= 0; r = next) {
    next = t->refs[r].next;
    t->refs[r].target = -1;
    t->refs[r].next = t->free_ref;
    t->free_ref = r;
  }
  free_parts(n);
  n->removed = true;
  n->parent = n->first = n->last = -1;
  n->next = t->free_node;
  t->free_node = i;
}

void bc_remove(bc_tree *t, int node) {
  if (t->nodes[node].parent >= 0) unlink_child(t, node);
  release(t, node);
  for (int r = 0; r < t->nrefs; r++) {
    bc_ref_entry *ref = &t->refs[r];
    if (ref->target < 0) continue;
    for (int k = 0; k < ref->count; k++) {
      if (ref->terms[k].node >= 0 && t->nodes[ref->terms[k].node].removed) ref->lost = true;
    }
  }
  t->stale = true;
}

int bc_parent(const bc_tree *t, int node) {
  return t->nodes[node].parent;
}

int bc_first(const bc_tree *t, int node) {
  return t->nodes[node].first;
}

int bc_next(const bc_tree *t, int node) {
  return t->nodes[node].next;
}

void bc_dirty(bc_tree *t, int node) {
  for (; node >= 0 && !t->nodes[node].dirty; node = t->nodes[node].parent) t->nodes[node].dirty = true;
}

static bool contains(const bc_tree *t, int ancestor, int k) {
  for (; k >= 0; k = t->nodes[k].parent) {
    if (k == ancestor) return true;
  }
  return false;
}

static int common(const bc_tree *t, int a, int b) {
  for (; a >= 0; a = t->nodes[a].parent) {
    if (contains(t, a, b)) return a;
  }
  return -1;
}

static int branch(const bc_tree *t, int k, int ancestor) {
  while (t->nodes[k].parent != ancestor) k = t->nodes[k].parent;
  return k;
}

static bool precedes(const bc_tree *t, int a, int b) {
  for (int k = t->nodes[a].next; k >= 0; k = t->nodes[k].next) {
    if (k == b) return true;
  }
  return false;
}

static bool term_holds(const bc_tree *t, const bc_ref_entry *ref, int source) {
  int target = ref->target;
  if (source == BC_PARENT) return true;
  int l = common(t, source, target);
  if (l < 0 || l == source || l == target) return false;
  int s = branch(t, source, l), b = branch(t, target, l);
  const bc_node *bs = &t->nodes[s], *bt = &t->nodes[b], *c = &t->nodes[l];
  if (ref->prop > BC_P_MAXH) return t->nodes[target].style.overlay && l == t->nodes[target].parent && (!bs->style.overlay || precedes(t, s, target));
  if (bs->style.overlay) return bt->style.overlay && precedes(t, s, b);
  if (bt->style.overlay) return true;
  bool flow = c->text == NULL && c->style.kind == BC_FLOW && !c->style.wrap;
  return flow && !flexible(&bs->style) && (flexible(&bt->style) || !bt->source || precedes(t, s, b));
}

static bool trail_holds(const bc_tree *t, int i) {
  int r = t->nodes[i].style.trail;
  return r >= 0 && r != i && !t->nodes[r].removed && t->nodes[r].style.overlay && t->nodes[r].parent == t->nodes[i].parent;
}

static bc_result check(bc_tree *t) {
  if (t->nrefs == 0 && !t->trails) return BC_OK;
  for (int i = 0; i < t->count; i++) {
    t->nodes[i].source = false;
    t->nodes[i].trailer_of = -1;
  }
  for (int r = 0; r < t->nrefs; r++) {
    const bc_ref_entry *ref = &t->refs[r];
    if (ref->target < 0 || ref->lost) continue;
    for (int k = 0; k < ref->count && ref->prop <= BC_P_MAXH; k++) {
      for (int s = ref->terms[k].node; s >= 0; s = t->nodes[s].parent) t->nodes[s].source = true;
    }
  }
  for (int r = 0; r < t->nrefs; r++) {
    const bc_ref_entry *ref = &t->refs[r];
    if (ref->target < 0) continue;
    if (ref->lost) return BC_BAD_REF;
    for (int k = 0; k < ref->count; k++) {
      if (!term_holds(t, ref, ref->terms[k].node)) return BC_BAD_REF;
    }
  }
  for (int i = 0; i < t->count; i++) {
    const bc_node *n = &t->nodes[i];
    if (n->removed || n->text == NULL || n->style.trail == -1) continue;
    if (!trail_holds(t, i)) return BC_BAD_REF;
    t->nodes[n->style.trail].trailer_of = i;
  }
  return BC_OK;
}

bc_result bc_layout(bc_tree *t, int root, float width, float height, bool rtl) {
  t->nchanged = 0;
  if (t->stale) {
    bc_result valid = check(t);
    if (valid != BC_OK) return valid;
    t->stale = false;
  }
  if (rtl != t->rtl) {
    for (int i = 0; i < t->count; i++) t->nodes[i].dirty = true;
  }
  t->rtl = rtl;
  t->failed = false;
  bc_node *r = &t->nodes[root];
  r->pos[BC_X] = r->pos[BC_Y] = 0;
  bc_limits limits = {
      {isfinite(width) ? width : 0, isfinite(height) ? height : 0},
      {width, height},
      {width, height},
      {0, 0},
  };
  measure(t, root, &limits);
  place(t, root, t->nodes[root].size[BC_X], t->nodes[root].size[BC_Y]);
  place_anchored(t, root);
  finish(t, root, 0, 0, t->nodes[root].final[BC_X], rtl, false);
  return t->failed ? BC_FAILED : BC_OK;
}

bc_frame bc_frame_of(const bc_tree *t, int node) {
  return t->nodes[node].frame;
}

bc_metrics bc_metrics_of(const bc_tree *t, int node) {
  return t->nodes[node].metrics;
}

int bc_changed(const bc_tree *t, const int **nodes) {
  *nodes = t->changed;
  return t->nchanged;
}

bool bc_hidden(const bc_tree *t, int node) {
  return t->nodes[node].hidden_out;
}

float bc_scale_of(const bc_tree *t, int node) {
  return t->nodes[node].scale;
}

bc_stats bc_stats_of(const bc_tree *t) {
  return t->stats;
}

void bc_reset_stats(bc_tree *t) {
  memset(&t->stats, 0, sizeof t->stats);
}
