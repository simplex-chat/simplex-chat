#include "sxlayout.h"

#include <math.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

#include "layout.h"

typedef struct {
  SxlTree *tree;
  int64_t id;
  float width, scale;
  SxlWidthMode mode;
  bool measured;
} SxlText;

typedef struct {
  SxlNode id;
  bool live;
  SxlAlign items, self;
  SxlTextWidth text_width;
  bc_length basis;
  SxlText *text;
  uint32_t mark;
} SxlEntry;

typedef struct {
  SxlNode id;
  int index;
} SxlSlot;

struct SxlTree {
  bc_tree *engine;
  SxlMeasure measure;
  void *ctx;
  SxlDirection direction;
  SxlEntry *entries;
  int nentries;
  SxlSlot *slots;
  int nslots, used;
  uint32_t stamp;
};

static uint32_t hash(SxlNode id) {
  uint32_t h = id;
  h ^= h >> 16;
  h *= 0x7feb352dU;
  h ^= h >> 15;
  h *= 0x846ca68bU;
  h ^= h >> 16;
  return h;
}

static int find(const SxlTree *t, SxlNode id) {
  if (t->nslots == 0) return -1;
  uint32_t mask = (uint32_t)t->nslots - 1;
  for (uint32_t s = hash(id) & mask;; s = (s + 1) & mask) {
    if (t->slots[s].index < 0) return -1;
    if (t->slots[s].id == id) return t->slots[s].index;
  }
}

static void put(SxlSlot *slots, int nslots, SxlNode id, int index) {
  uint32_t mask = (uint32_t)nslots - 1, s = hash(id) & mask;
  while (slots[s].index >= 0) s = (s + 1) & mask;
  slots[s].id = id;
  slots[s].index = index;
}

static bool insert(SxlTree *t, SxlNode id, int index) {
  if (2 * (t->used + 1) > t->nslots) {
    int nslots = t->nslots > 0 ? 2 * t->nslots : 64;
    SxlSlot *slots = malloc((size_t)nslots * sizeof *slots);
    if (slots == NULL) return false;
    for (int s = 0; s < nslots; s++) slots[s].index = -1;
    for (int s = 0; s < t->nslots; s++) {
      if (t->slots[s].index >= 0) put(slots, nslots, t->slots[s].id, t->slots[s].index);
    }
    free(t->slots);
    t->slots = slots;
    t->nslots = nslots;
  }
  put(t->slots, t->nslots, id, index);
  t->used++;
  return true;
}

static void erase(SxlTree *t, SxlNode id) {
  uint32_t mask = (uint32_t)t->nslots - 1, hole = hash(id) & mask;
  while (t->slots[hole].index < 0 || t->slots[hole].id != id) hole = (hole + 1) & mask;
  for (uint32_t j = (hole + 1) & mask; t->slots[j].index >= 0; j = (j + 1) & mask) {
    uint32_t home = hash(t->slots[j].id) & mask;
    if (((j - home) & mask) >= ((j - hole) & mask)) {
      t->slots[hole] = t->slots[j];
      hole = j;
    }
  }
  t->slots[hole].index = -1;
  t->used--;
}

static bool reserve(SxlTree *t, int count) {
  if (count <= t->nentries) return true;
  int nentries = t->nentries > 0 ? 2 * t->nentries : 64;
  while (nentries < count) nentries *= 2;
  SxlEntry *entries = realloc(t->entries, (size_t)nentries * sizeof *entries);
  if (entries == NULL) return false;
  memset(entries + t->nentries, 0, (size_t)(nentries - t->nentries) * sizeof *entries);
  t->entries = entries;
  t->nentries = nentries;
  return true;
}

static uint32_t next_stamp(SxlTree *t) {
  if (++t->stamp == 0) {
    for (int i = 0; i < t->nentries; i++) t->entries[i].mark = 0;
    t->stamp = 1;
  }
  return t->stamp;
}

static bc_metrics measure_text(void *text, float width, bc_mode mode, float scale) {
  SxlText *x = text;
  SxlTree *t = x->tree;
  x->width = width;
  x->mode = (SxlWidthMode)mode;
  x->scale = scale;
  x->measured = true;
  SxlTextMetrics m = t->measure(t->ctx, x->id, width, x->mode, scale, t->direction);
  bc_metrics r = {m.width, m.height, m.firstBaseline, m.lastBaseline, m.lastLineEnd, m.longestLine, m.lineCount, m.direction == SXL_RTL};
  return r;
}

static bc_frame no_range(void *text, float width, float scale, int from, int to) {
  (void)text;
  (void)width;
  (void)scale;
  (void)from;
  (void)to;
  bc_frame none = {0, 0, 0, 0};
  return none;
}

SxlTree *sxl_tree_new(SxlMeasure measure, void *ctx, float pointScale) {
  if (measure == NULL || !isfinite(pointScale) || pointScale <= 0) return NULL;
  SxlTree *t = calloc(1, sizeof *t);
  if (t == NULL) return NULL;
  t->engine = bc_new(measure_text, no_range, 0);
  if (t->engine == NULL) {
    free(t);
    return NULL;
  }
  bc_set_point_scale(t->engine, pointScale);
  t->measure = measure;
  t->ctx = ctx;
  return t;
}

void sxl_tree_free(SxlTree *t) {
  if (t == NULL) return;
  for (int i = 0; i < t->nentries; i++) {
    if (t->entries[i].live) free(t->entries[i].text);
  }
  bc_free(t->engine);
  free(t->entries);
  free(t->slots);
  free(t);
}

static SxlResult add_node(SxlTree *t, SxlNode id, SxlText *text) {
  if (find(t, id) >= 0) return SXL_BAD_ARG;
  bc_style style = bc_default_style();
  int i = bc_add(t->engine, -1, &style, text);
  if (i < 0) return SXL_BAD_TREE;
  if (!reserve(t, i + 1) || !insert(t, id, i)) {
    bc_remove(t->engine, i);
    return SXL_BAD_TREE;
  }
  SxlEntry *e = &t->entries[i];
  memset(e, 0, sizeof *e);
  e->id = id;
  e->live = true;
  e->items = SXL_ALIGN_STRETCH;
  e->self = SXL_ALIGN_AUTO;
  e->text_width = SXL_TEXT_CSS;
  e->basis = style.basis;
  e->text = text;
  return SXL_OK;
}

SxlResult sxl_box(SxlTree *t, SxlNode node) {
  if (t == NULL) return SXL_BAD_ARG;
  return add_node(t, node, NULL);
}

SxlResult sxl_text(SxlTree *t, SxlNode node, int64_t textId) {
  if (t == NULL) return SXL_BAD_ARG;
  if (find(t, node) >= 0) return SXL_BAD_ARG;
  SxlText *text = calloc(1, sizeof *text);
  if (text == NULL) return SXL_BAD_TREE;
  text->tree = t;
  text->id = textId;
  SxlResult result = add_node(t, node, text);
  if (result != SXL_OK) free(text);
  return result;
}

static bc_align engine_align(SxlAlign align) {
  switch (align) {
    case SXL_ALIGN_START:
      return BC_ALIGN_START;
    case SXL_ALIGN_CENTER:
      return BC_ALIGN_CENTER;
    case SXL_ALIGN_END:
      return BC_ALIGN_END;
    default:
      return BC_STRETCH;
  }
}

static void apply(SxlTree *t, int i) {
  const SxlEntry *e = &t->entries[i];
  int parent = bc_parent(t->engine, i);
  SxlAlign align = e->self != SXL_ALIGN_AUTO ? e->self : parent >= 0 ? t->entries[parent].items : SXL_ALIGN_STRETCH;
  bc_style s = bc_style_of(t->engine, i);
  s.align = engine_align(align);
  s.longest = e->text_width == SXL_TEXT_FIT;
  s.basis = e->basis;
  if (e->basis.unit == BC_AUTO && e->text_width == SXL_TEXT_FIT) s.basis.unit = BC_FIT;
  bc_set_style(t->engine, i, &s);
}

static void apply_children(SxlTree *t, int i) {
  for (int k = bc_first(t->engine, i); k >= 0; k = bc_next(t->engine, k)) apply(t, k);
}

SxlResult sxl_style_enum(SxlTree *t, SxlNode node, SxlEnumStyle style, int32_t value) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, node);
  if (i < 0) return SXL_NO_NODE;
  SxlEntry *e = &t->entries[i];
  bc_style s = bc_style_of(t->engine, i);
  switch (style) {
    case SXL_S_FLEX_DIRECTION:
      if (value != SXL_FLEX_COLUMN && value != SXL_FLEX_ROW) return SXL_BAD_ARG;
      s.direction = value == SXL_FLEX_ROW ? BC_ROW : BC_COLUMN;
      break;
    case SXL_S_WRAP:
      if (value != SXL_NO_WRAP && value != SXL_WRAP) return SXL_BAD_ARG;
      s.wrap = value == SXL_WRAP;
      break;
    case SXL_S_JUSTIFY:
      if (value < SXL_JUSTIFY_START || value > SXL_JUSTIFY_SPACE_BETWEEN) return SXL_BAD_ARG;
      s.pack = value == SXL_JUSTIFY_CENTER ? BC_PACK_CENTER : value == SXL_JUSTIFY_END ? BC_PACK_END : value == SXL_JUSTIFY_SPACE_BETWEEN ? BC_PACK_BETWEEN : BC_PACK_START;
      break;
    case SXL_S_ALIGN_ITEMS:
      if (value < SXL_ALIGN_STRETCH || value > SXL_ALIGN_END) return SXL_BAD_ARG;
      e->items = (SxlAlign)value;
      apply_children(t, i);
      return SXL_OK;
    case SXL_S_ALIGN_SELF:
      if (value < SXL_ALIGN_AUTO || value > SXL_ALIGN_END) return SXL_BAD_ARG;
      e->self = (SxlAlign)value;
      apply(t, i);
      return SXL_OK;
    case SXL_S_POSITION_TYPE:
      if (value != SXL_POSITION_RELATIVE && value != SXL_POSITION_ABSOLUTE) return SXL_BAD_ARG;
      s.overlay = value == SXL_POSITION_ABSOLUTE;
      break;
    case SXL_S_TEXT_WIDTH:
      if (e->text == NULL || (value != SXL_TEXT_CSS && value != SXL_TEXT_FIT)) return SXL_BAD_ARG;
      e->text_width = (SxlTextWidth)value;
      apply(t, i);
      return SXL_OK;
    default:
      return SXL_BAD_ARG;
  }
  bc_set_style(t->engine, i, &s);
  return SXL_OK;
}

SxlResult sxl_style_float(SxlTree *t, SxlNode node, SxlFloatStyle style, float value) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, node);
  if (i < 0) return SXL_NO_NODE;
  if (!isfinite(value) || value < 0) return SXL_BAD_ARG;
  bc_style s = bc_style_of(t->engine, i);
  switch (style) {
    case SXL_S_GROW:
      s.grow = value;
      break;
    case SXL_S_SHRINK:
      s.shrink = value;
      break;
    case SXL_S_ASPECT_RATIO:
      s.ratio = value;
      break;
    default:
      return SXL_BAD_ARG;
  }
  bc_set_style(t->engine, i, &s);
  return SXL_OK;
}

static bool length_of(SxlValue value, bool percent, bool automatic, bc_length *out) {
  out->offset = 0;
  out->value = value.value;
  switch (value.unit) {
    case SXL_POINTS:
      out->unit = BC_POINTS;
      return isfinite(value.value);
    case SXL_PERCENT:
      out->unit = BC_PERCENT;
      return percent && isfinite(value.value);
    case SXL_AUTO:
      out->unit = BC_AUTO;
      out->value = 0;
      return automatic;
    default:
      return false;
  }
}

static int edge_sides(SxlEdge edge, int sides[4]) {
  switch (edge) {
    case SXL_EDGE_TOP:
      sides[0] = BC_TOP;
      return 1;
    case SXL_EDGE_BOTTOM:
      sides[0] = BC_BOTTOM;
      return 1;
    case SXL_EDGE_START:
      sides[0] = BC_START;
      return 1;
    case SXL_EDGE_END:
      sides[0] = BC_END;
      return 1;
    case SXL_EDGE_HORIZONTAL:
      sides[0] = BC_START;
      sides[1] = BC_END;
      return 2;
    case SXL_EDGE_VERTICAL:
      sides[0] = BC_TOP;
      sides[1] = BC_BOTTOM;
      return 2;
    case SXL_EDGE_ALL:
      sides[0] = BC_START;
      sides[1] = BC_TOP;
      sides[2] = BC_END;
      sides[3] = BC_BOTTOM;
      return 4;
    default:
      return 0;
  }
}

SxlResult sxl_style_value(SxlTree *t, SxlNode node, SxlValueStyle style, SxlEdge edge, SxlValue value) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, node);
  if (i < 0) return SXL_NO_NODE;
  bc_style s = bc_style_of(t->engine, i);
  bc_length length;
  int sides[4], count = edge_sides(edge, sides);
  bool edged = style == SXL_S_MARGIN || style == SXL_S_PADDING || style == SXL_S_INSET;
  if (count == 0 || (!edged && edge != SXL_EDGE_ALL)) return SXL_BAD_ARG;
  switch (style) {
    case SXL_S_BASIS:
      if (!length_of(value, true, true, &length) || length.value < 0) return SXL_BAD_ARG;
      t->entries[i].basis = length;
      apply(t, i);
      return SXL_OK;
    case SXL_S_WIDTH:
    case SXL_S_HEIGHT:
    case SXL_S_MIN_WIDTH:
    case SXL_S_MIN_HEIGHT:
    case SXL_S_MAX_WIDTH:
    case SXL_S_MAX_HEIGHT: {
      if (!length_of(value, true, true, &length) || length.value < 0) return SXL_BAD_ARG;
      int axis = style == SXL_S_WIDTH || style == SXL_S_MIN_WIDTH || style == SXL_S_MAX_WIDTH ? BC_X : BC_Y;
      bc_length *field = style == SXL_S_WIDTH || style == SXL_S_HEIGHT ? &s.size[axis] : style == SXL_S_MIN_WIDTH || style == SXL_S_MIN_HEIGHT ? &s.min[axis] : &s.max[axis];
      *field = length;
      break;
    }
    case SXL_S_GAP:
      if (!length_of(value, false, false, &length) || length.value < 0) return SXL_BAD_ARG;
      s.gap = length.value;
      break;
    case SXL_S_MARGIN:
    case SXL_S_PADDING:
      if (!length_of(value, false, false, &length) || (style == SXL_S_PADDING && length.value < 0)) return SXL_BAD_ARG;
      for (int k = 0; k < count; k++) (style == SXL_S_MARGIN ? s.margin : s.padding)[sides[k]] = length.value;
      break;
    case SXL_S_INSET:
      if (!length_of(value, true, true, &length)) return SXL_BAD_ARG;
      for (int k = 0; k < count; k++) s.inset[sides[k]] = length;
      break;
    default:
      return SXL_BAD_ARG;
  }
  bc_set_style(t->engine, i, &s);
  return SXL_OK;
}

SxlResult sxl_set_children(SxlTree *t, SxlNode parent, const SxlNode *children, int32_t count) {
  if (t == NULL || count < 0 || (count > 0 && children == NULL)) return SXL_BAD_ARG;
  int p = find(t, parent);
  if (p < 0) return SXL_NO_NODE;
  if (t->entries[p].text != NULL && count > 0) return SXL_BAD_ARG;
  int previous = 0;
  for (int k = bc_first(t->engine, p); k >= 0; k = bc_next(t->engine, k)) previous++;
  int *indices = malloc((size_t)(count + previous + 1) * sizeof *indices);
  if (indices == NULL) return SXL_BAD_TREE;
  uint32_t ancestors = next_stamp(t);
  for (int k = p; k >= 0; k = bc_parent(t->engine, k)) t->entries[k].mark = ancestors;
  uint32_t seen = next_stamp(t);
  SxlResult result = SXL_OK;
  for (int j = 0; j < count && result == SXL_OK; j++) {
    int c = find(t, children[j]);
    if (c < 0) {
      result = SXL_NO_NODE;
    } else if (t->entries[c].mark == ancestors) {
      result = SXL_CYCLE;
    } else if (t->entries[c].mark == seen) {
      result = SXL_BAD_ARG;
    } else {
      t->entries[c].mark = seen;
      indices[j] = c;
    }
  }
  if (result == SXL_OK) {
    int *old = indices + count, j = 0;
    for (int k = bc_first(t->engine, p); k >= 0; k = bc_next(t->engine, k)) old[j++] = k;
    bc_set_children(t->engine, p, indices, count);
    for (j = 0; j < previous; j++) apply(t, old[j]);
    for (j = 0; j < count; j++) apply(t, indices[j]);
  }
  free(indices);
  return result;
}

SxlResult sxl_text_changed(SxlTree *t, SxlNode text) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, text);
  if (i < 0) return SXL_NO_NODE;
  if (t->entries[i].text == NULL) return SXL_BAD_ARG;
  bc_dirty(t->engine, i);
  return SXL_OK;
}

SxlResult sxl_trail(SxlTree *t, SxlNode text, SxlNode trailer, SxlTrailRule rule) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, text), r = find(t, trailer);
  if (i < 0 || r < 0) return SXL_NO_NODE;
  if (t->entries[i].text == NULL || i == r) return SXL_BAD_ARG;
  if (rule != SXL_TRAIL_BELOW_IF_DIRECTIONS_DIFFER && rule != SXL_TRAIL_BELOW_IF_RTL) return SXL_BAD_ARG;
  bc_trail(t->engine, i, r, rule == SXL_TRAIL_BELOW_IF_RTL ? BC_TRAIL_BELOW_IF_RTL : BC_TRAIL_BELOW_IF_DIRECTIONS_DIFFER);
  return SXL_OK;
}

static bool engine_prop(SxlProp prop, bc_prop *out) {
  static const bc_prop props[] = {BC_P_W, BC_P_H, BC_P_MINW, BC_P_MAXW, BC_P_MINH, BC_P_MAXH, BC_P_X, BC_P_R, BC_P_Y, BC_P_B, BC_P_CX, BC_P_CY, BC_P_BL};
  if (prop < SXL_WIDTH || prop > SXL_LAST_BASELINE) return false;
  *out = props[prop];
  return true;
}

SxlResult sxl_ref(SxlTree *t, SxlNode target, SxlProp prop, SxlNode source, SxlProp sourceProp, float factor, float offset) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, target), s = find(t, source);
  if (i < 0 || s < 0) return SXL_NO_NODE;
  bc_prop to, from;
  if (!engine_prop(prop, &to) || !engine_prop(sourceProp, &from) || !isfinite(factor) || !isfinite(offset)) return SXL_BAD_ARG;
  bool size = to <= BC_P_MAXH;
  if (size ? from != BC_P_W && from != BC_P_H : from >= BC_P_MINW && from <= BC_P_MAXH) return SXL_BAD_ARG;
  bc_term term = {s, from, factor};
  switch (bc_ref(t->engine, i, to, &term, 1, offset)) {
    case BC_OK:
      return SXL_OK;
    case BC_CYCLE:
      return SXL_CYCLE;
    default:
      return SXL_BAD_TREE;
  }
}

static void forget(SxlTree *t, int i) {
  for (int k = bc_first(t->engine, i); k >= 0; k = bc_next(t->engine, k)) forget(t, k);
  SxlEntry *e = &t->entries[i];
  erase(t, e->id);
  free(e->text);
  e->text = NULL;
  e->live = false;
}

SxlResult sxl_remove(SxlTree *t, SxlNode node) {
  if (t == NULL) return SXL_BAD_ARG;
  int i = find(t, node);
  if (i < 0) return SXL_NO_NODE;
  forget(t, i);
  bc_remove(t->engine, i);
  return SXL_OK;
}

SxlResult sxl_layout(SxlTree *t, SxlNode root, float width, float height, SxlDirection direction) {
  if (t == NULL || isnan(width) || isnan(height) || width < 0 || height < 0) return SXL_BAD_ARG;
  if (direction != SXL_LTR && direction != SXL_RTL) return SXL_BAD_ARG;
  int i = find(t, root);
  if (i < 0) return SXL_NO_NODE;
  if (bc_parent(t->engine, i) >= 0) return SXL_BAD_ARG;
  t->direction = direction;
  switch (bc_layout(t->engine, i, width, height, direction == SXL_RTL)) {
    case BC_OK:
      return SXL_OK;
    case BC_BAD_REF:
      return SXL_BAD_REF;
    default:
      return SXL_BAD_TREE;
  }
}

SxlResult sxl_frame(const SxlTree *t, SxlNode node, SxlFrame *frame) {
  if (t == NULL || frame == NULL) return SXL_BAD_ARG;
  int i = find(t, node);
  if (i < 0) return SXL_NO_NODE;
  bc_frame f = bc_frame_of(t->engine, i);
  bc_metrics m = bc_metrics_of(t->engine, i);
  bool text = t->entries[i].text != NULL;
  frame->x = f.x;
  frame->y = f.y;
  frame->width = f.width;
  frame->height = f.height;
  frame->firstBaseline = text ? m.first_baseline : 0;
  frame->lastBaseline = text ? m.last_baseline : 0;
  return SXL_OK;
}

SxlResult sxl_text_call(const SxlTree *t, SxlNode text, float *maxWidth, SxlWidthMode *widthMode, float *scale) {
  if (t == NULL || maxWidth == NULL || widthMode == NULL || scale == NULL) return SXL_BAD_ARG;
  int i = find(t, text);
  if (i < 0) return SXL_NO_NODE;
  const SxlText *x = t->entries[i].text;
  if (x == NULL || !x->measured) return SXL_BAD_ARG;
  *maxWidth = x->width;
  *widthMode = x->mode;
  *scale = x->scale;
  return SXL_OK;
}

int32_t sxl_changed(const SxlTree *t, SxlNode *out, int32_t capacity) {
  if (t == NULL) return 0;
  const int *changed;
  int count = bc_changed(t->engine, &changed), listed = 0;
  for (int k = 0; k < count; k++) {
    const SxlEntry *e = &t->entries[changed[k]];
    if (!e->live) continue;
    if (out != NULL && listed < capacity) out[listed] = e->id;
    listed++;
  }
  return listed;
}
