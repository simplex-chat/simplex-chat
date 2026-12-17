#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "layout.h"

#define AHEM 10.0f
#define ASCENT 8.0f

typedef struct {
  int count;
  int *segments;
} Text;

typedef struct {
  int parent;
  bool text;
  bc_style style;
  Text content;
  bc_track *tracks;
  float expected[4];
} Spec;

static void fail(const char *message, const char *detail) {
  fprintf(stderr, "%s%s\n", message, detail);
  exit(2);
}

static bc_metrics measure_ahem(void *context, float width, bc_mode mode, float scale) {
  const Text *t = context;
  (void)scale;
  float min_content = 0, max_content = 0;
  for (int k = 0; k < t->count; k++) {
    min_content = fmaxf(min_content, t->segments[k] * AHEM);
    max_content += t->segments[k] * AHEM;
  }
  float w = mode == BC_UNBOUNDED ? max_content : mode == BC_AT_MOST ? fmaxf(min_content, fminf(width, max_content)) : width;
  int capacity = (int)floorf(w / AHEM + 0.001f), lines = 1, current = 0;
  float longest = 0;
  for (int k = 0; k < t->count; k++) {
    int s = t->segments[k];
    if (current + s > capacity && current > 0) {
      lines++;
      longest = fmaxf(longest, current * AHEM);
      current = s;
    } else {
      current += s;
    }
  }
  longest = fmaxf(longest, current * AHEM);
  bc_metrics m;
  m.width = w;
  m.height = lines * AHEM;
  m.first_baseline = ASCENT;
  m.last_baseline = ASCENT + AHEM * (float)(lines - 1);
  m.last_line_end = current * AHEM;
  m.longest_line = longest;
  m.lines = lines;
  m.rtl = false;
  return m;
}

static bc_frame no_range(void *context, float width, float scale, int from, int to) {
  (void)context;
  (void)width;
  (void)scale;
  (void)from;
  (void)to;
  bc_frame none = {0, 0, 0, 0};
  return none;
}

static bc_length length(const char *v) {
  bc_length l = {BC_POINTS, 0, 0};
  if (strcmp(v, "auto") == 0) {
    l.unit = BC_AUTO;
    return l;
  }
  char *end;
  l.value = strtof(v, &end);
  if (*end == '%') {
    l.unit = BC_PERCENT;
    l.offset = end[1] == '+' ? strtof(end + 2, NULL) : 0;
  }
  return l;
}

static void four(const char *v, float out[4]) {
  if (sscanf(v, "%f,%f,%f,%f", &out[0], &out[1], &out[2], &out[3]) != 4) fail("bad edges ", v);
}

static void four_lengths(const char *v, bc_length out[4]) {
  char parts[4][32];
  if (sscanf(v, "%31[^,],%31[^,],%31[^,],%31s", parts[0], parts[1], parts[2], parts[3]) != 4) fail("bad insets ", v);
  for (int k = 0; k < 4; k++) out[k] = length(parts[k]);
}

static bc_align align_named(const char *v) {
  if (strcmp(v, "start") == 0) return BC_ALIGN_START;
  if (strcmp(v, "center") == 0) return BC_ALIGN_CENTER;
  if (strcmp(v, "end") == 0) return BC_ALIGN_END;
  return BC_STRETCH;
}

static bc_pack pack_named(const char *v) {
  if (strcmp(v, "center") == 0) return BC_PACK_CENTER;
  if (strcmp(v, "end") == 0) return BC_PACK_END;
  if (strcmp(v, "between") == 0) return BC_PACK_BETWEEN;
  return BC_PACK_START;
}

static void parse_text(Text *t, const char *v) {
  t->count = 1;
  for (const char *c = v; *c; c++) t->count += *c == '.';
  t->segments = malloc((size_t)t->count * sizeof *t->segments);
  if (t->segments == NULL) fail("out of memory", "");
  const char *c = v;
  for (int k = 0; k < t->count; k++) {
    t->segments[k] = atoi(c);
    const char *dot = strchr(c, '.');
    c = dot != NULL ? dot + 1 : c + strlen(c);
  }
}

static bc_track *parse_tracks(const char *v, int *count) {
  int n = 1;
  for (const char *c = v; *c; c++) n += *c == ',';
  bc_track *out = calloc((size_t)n, sizeof *out);
  if (out == NULL) fail("out of memory", "");
  const char *c = v;
  for (int k = 0; k < n; k++) {
    out[k].kind = *c == 'm' ? BC_TRACK_MAX : *c == 'f' ? BC_TRACK_FR : BC_TRACK_POINTS;
    out[k].value = *c == 'm' ? 0 : strtof(c + 1, NULL);
    const char *comma = strchr(c, ',');
    c = comma != NULL ? comma + 1 : c + strlen(c);
  }
  *count = n;
  return out;
}

static char *next_field(char **cursor) {
  char *start = *cursor;
  while (*start == ' ') start++;
  if (*start == '\0') return NULL;
  char *end = strchr(start, ' ');
  if (end != NULL) {
    *end = '\0';
    *cursor = end + 1;
  } else {
    *cursor = start + strlen(start);
  }
  return start;
}

static void parse_node(Spec *spec, char *line) {
  memset(spec, 0, sizeof *spec);
  spec->style = bc_default_style();
  spec->style.direction = BC_ROW;
  char *cursor = line + 2, *field = next_field(&cursor);
  if (field == NULL) fail("bad node ", line);
  spec->parent = atoi(field);
  bc_style *s = &spec->style;
  while ((field = next_field(&cursor)) != NULL) {
    char *value = strchr(field, '=');
    if (value != NULL) *value++ = '\0';
    if (strcmp(field, "text") == 0) {
      spec->text = true;
      parse_text(&spec->content, value);
    } else if (strcmp(field, "grid") == 0) {
      s->kind = BC_GRID;
      spec->tracks = parse_tracks(value, &s->ntracks);
      s->tracks = spec->tracks;
    } else if (strcmp(field, "cell") == 0) {
      if (sscanf(value, "%d.%d", &s->row, &s->column) != 2) fail("bad cell ", value);
    } else if (strcmp(field, "dir") == 0) s->direction = strcmp(value, "row") == 0 ? BC_ROW : BC_COLUMN;
    else if (strcmp(field, "wrap") == 0) s->wrap = true;
    else if (strcmp(field, "grow") == 0) s->grow = strtof(value, NULL);
    else if (strcmp(field, "shrink") == 0) s->shrink = strtof(value, NULL);
    else if (strcmp(field, "basis") == 0) s->basis = length(value);
    else if (strcmp(field, "w") == 0) s->size[BC_X] = length(value);
    else if (strcmp(field, "h") == 0) s->size[BC_Y] = length(value);
    else if (strcmp(field, "minw") == 0) s->min[BC_X] = length(value);
    else if (strcmp(field, "minh") == 0) s->min[BC_Y] = length(value);
    else if (strcmp(field, "maxw") == 0) s->max[BC_X] = length(value);
    else if (strcmp(field, "maxh") == 0) s->max[BC_Y] = length(value);
    else if (strcmp(field, "m") == 0) four(value, s->margin);
    else if (strcmp(field, "p") == 0) four(value, s->padding);
    else if (strcmp(field, "ins") == 0) four_lengths(value, s->inset);
    else if (strcmp(field, "gap") == 0) s->gap = strtof(value, NULL);
    else if (strcmp(field, "ar") == 0) s->ratio = strtof(value, NULL);
    else if (strcmp(field, "abs") == 0) s->overlay = true;
    else if (strcmp(field, "al") == 0) s->align = align_named(value);
    else if (strcmp(field, "jc") == 0) s->pack = pack_named(value);
    else if (strcmp(field, "hide") == 0) {
      s->when.kind = BC_COND_SIZE;
      s->when.left = BC_AVAILABLE_WIDTH;
      s->when.op = BC_LT;
      s->when.right = BC_CONSTANT;
      s->when.value = -1;
    } else fail("unknown property ", field);
  }
}

static bool run(const char *id, float vw, float vh, bool rtl, bool rounding, Spec *specs, int count) {
  bc_tree *tree = bc_new(measure_ahem, no_range, count + 1);
  int *ids = malloc((size_t)count * sizeof *ids);
  if (tree == NULL || ids == NULL) fail("out of memory", "");
  bc_style outer = bc_default_style();
  outer.direction = BC_COLUMN;
  int root = bc_add(tree, -1, &outer, NULL);
  for (int i = 0; i < count; i++) {
    int parent = specs[i].parent < 0 ? root : ids[specs[i].parent];
    ids[i] = bc_add(tree, parent, &specs[i].style, specs[i].text ? &specs[i].content : NULL);
  }
  bc_result result = bc_layout(tree, root, vw, vh, rtl);
  float tolerance = rounding ? 0.1f : 1.0f;
  int bad = 0;
  for (int i = 0; i < count; i++) {
    float got[4] = {0, 0, 0, 0};
    if (!bc_hidden(tree, ids[i])) {
      bc_frame f = bc_frame_of(tree, ids[i]);
      got[0] = f.x;
      got[1] = f.y;
      got[2] = f.width;
      got[3] = f.height;
    }
    float diff = 0;
    for (int k = 0; k < 4; k++) diff = fmaxf(diff, fabsf(got[k] - specs[i].expected[k]));
    if (diff < tolerance) continue;
    const float *e = specs[i].expected;
    printf("FAIL %s node %d expected %g %g %g %g got %g %g %g %g\n", id, i, e[0], e[1], e[2], e[3], got[0], got[1], got[2], got[3]);
    bad++;
  }
  if (result != BC_OK) printf("FAIL %s layout refused\n", id);
  bc_free(tree);
  free(ids);
  return bad == 0 && result == BC_OK;
}

static char *read_file(const char *path) {
  FILE *f = fopen(path, "rb");
  if (f == NULL) fail("cannot read ", path);
  fseek(f, 0, SEEK_END);
  long size = ftell(f);
  fseek(f, 0, SEEK_SET);
  char *data = malloc((size_t)size + 1);
  if (data == NULL || fread(data, 1, (size_t)size, f) != (size_t)size) fail("cannot read ", path);
  data[size] = '\0';
  fclose(f);
  return data;
}

int main(int argc, char **argv) {
  if (argc < 2) {
    fprintf(stderr, "usage: %s <fixtures>\n", argv[0]);
    return 2;
  }
  char *data = read_file(argv[1]);
  int capacity = 64, count = 0, expected = 0, tests = 0, passed = 0;
  Spec *specs = malloc((size_t)capacity * sizeof *specs);
  if (specs == NULL) fail("out of memory", "");
  char id[512] = "";
  float vw = INFINITY, vh = INFINITY;
  int rtl = 0, rounding = 1;
  for (char *line = data, *next; line != NULL; line = next) {
    next = strchr(line, '\n');
    if (next != NULL) *next++ = '\0';
    size_t len = strlen(line);
    if (len > 0 && line[len - 1] == '\r') line[--len] = '\0';
    if (strncmp(line, "test ", 5) == 0) {
      char w[32], h[32];
      if (sscanf(line + 5, "%511s %31s %31s %d %d", id, w, h, &rtl, &rounding) != 5) fail("bad test line ", line);
      vw = strcmp(w, "max") == 0 ? INFINITY : strtof(w, NULL);
      vh = strcmp(h, "max") == 0 ? INFINITY : strtof(h, NULL);
      for (int i = 0; i < count; i++) {
        free(specs[i].content.segments);
        free(specs[i].tracks);
      }
      count = expected = 0;
    } else if (strncmp(line, "n ", 2) == 0) {
      if (count == capacity) {
        capacity *= 2;
        specs = realloc(specs, (size_t)capacity * sizeof *specs);
        if (specs == NULL) fail("out of memory", "");
      }
      parse_node(&specs[count++], line);
    } else if (strncmp(line, "e ", 2) == 0) {
      if (expected >= count) fail("more expectations than nodes in ", id);
      float *e = specs[expected++].expected;
      if (sscanf(line + 2, "%f %f %f %f", &e[0], &e[1], &e[2], &e[3]) != 4) fail("bad expectation ", line);
    } else if (strcmp(line, "end") == 0) {
      if (expected != count) fail("expectations do not match nodes in ", id);
      tests++;
      passed += run(id, vw, vh, rtl != 0, rounding != 0, specs, count);
    }
  }
  printf("%s: %d of %d Chrome layouts passed\n", passed == tests ? "PASS" : "FAIL", passed, tests);
  return passed == tests ? 0 : 1;
}
