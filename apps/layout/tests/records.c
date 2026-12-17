#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#else
#include <time.h>
#endif

#include <math.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "layout.h"
#include "solver.h"

#define CHAR_WIDTH 8.0f
#define LINE_HEIGHT 20.0f
#define BASELINE 15.0f
#define FREE_NAMES 16
#define FREE 1000
#define CORE (2 * FREE)
#define RUNS 31
#define RUN_US 2e6

typedef enum { MODE_CSS, MODE_FIT } Mode;

static const char *const MODES[] = {"css", "fit"};

typedef struct {
  int *words, *starts, paragraphs;
  int max_lines;
  bool rtl;
} Text;

typedef struct {
  int parent, first, last, next;
  bool text, has_self;
  bc_align items, self;
  bc_style style;
  bc_track *tracks;
  char *refs;
} Spec;

typedef struct {
  int container;
  char *line;
} RelLine;

typedef struct {
  int node;
  long x, y, w, h;
  bool hidden;
} Expect;

typedef struct {
  char kind[16];
  Expect e;
} ExpectLine;

typedef struct {
  char name[64];
  float width, height;
  Spec *nodes;
  Text *texts;
  int count, capacity;
  RelLine *rels;
  int nrels, cap_rels;
  ExpectLine *expects;
  int nexpects, cap_expects;
  float env[4];
} Scenario;

typedef struct {
  long x, y, w, h;
  bool hidden;
} Frame;

typedef struct {
  int count;
  float longest, last;
  bool truncated;
} Lines;

static int g_failures = 0;

static void fail(const char *message, const char *detail) {
  fprintf(stderr, "%s%s\n", message, detail);
  exit(2);
}

static void *grow(void *items, int *capacity, int needed, size_t size) {
  if (needed <= *capacity) return items;
  int next = *capacity > 0 ? 2 * *capacity : 16;
  while (next < needed) next *= 2;
  void *grown = realloc(items, (size_t)next * size);
  if (grown == NULL) fail("out of memory", "");
  *capacity = next;
  return grown;
}

static void check(bool ok, const char *format, ...) {
  va_list args;
  va_start(args, format);
  printf("%s ", ok ? "PASS" : "FAIL");
  vprintf(format, args);
  printf("\n");
  va_end(args);
  if (!ok) g_failures++;
}

static double now_us(void) {
#ifdef _WIN32
  LARGE_INTEGER frequency, counter;
  QueryPerformanceFrequency(&frequency);
  QueryPerformanceCounter(&counter);
  return (double)counter.QuadPart / (double)frequency.QuadPart * 1e6;
#else
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (double)ts.tv_sec * 1e6 + (double)ts.tv_nsec / 1e3;
#endif
}

static Lines lay(const Text *t, bool bounded, float max_width, float scale) {
  Lines l = {0, 0, 0, false};
  float width = CHAR_WIDTH * scale;
  for (int p = 0; p < t->paragraphs; p++) {
    int cur = -1;
    for (int k = t->starts[p]; k < t->starts[p + 1]; k++) {
      int w = t->words[k];
      if (cur < 0) {
        cur = w;
      } else if (!bounded || (cur + 1 + w) * width <= max_width + 0.01f) {
        cur += 1 + w;
      } else {
        l.count++;
        if (t->max_lines == 0 || l.count <= t->max_lines) {
          l.longest = fmaxf(l.longest, cur * width);
          l.last = cur * width;
        }
        cur = w;
      }
    }
    l.count++;
    if (t->max_lines == 0 || l.count <= t->max_lines) {
      l.longest = fmaxf(l.longest, (cur < 0 ? 0 : cur) * width);
      l.last = (cur < 0 ? 0 : cur) * width;
    }
  }
  if (t->max_lines > 0 && l.count > t->max_lines) {
    l.count = t->max_lines;
    l.truncated = true;
    if (bounded) {
      l.longest = max_width;
      l.last = fminf(l.last, max_width);
    }
  }
  return l;
}

static bc_metrics measure_node(void *context, float width, bc_mode mode, float scale) {
  const Text *t = context;
  bool bounded = mode != BC_UNBOUNDED;
  Lines l = lay(t, bounded, width, scale);
  float max_content = bounded ? lay(t, false, width, scale).longest : l.longest;
  bc_metrics m;
  m.width = mode == BC_UNBOUNDED ? max_content : mode == BC_EXACTLY ? width : fminf(max_content, width);
  m.height = l.count * LINE_HEIGHT * scale;
  m.first_baseline = BASELINE * scale;
  m.last_baseline = BASELINE * scale + LINE_HEIGHT * scale * (float)(l.count > 0 ? l.count - 1 : 0);
  m.last_line_end = l.last;
  m.longest_line = bounded ? fminf(l.longest, width) : l.longest;
  m.lines = l.count;
  m.rtl = t->rtl;
  return m;
}

static bc_frame range_of(void *context, float width, float scale, int from, int to) {
  const Text *t = context;
  float cw = CHAR_WIDTH * scale, lh = LINE_HEIGHT * scale;
  bool bounded = isfinite(width);
  int line = 0, index = 0, start = 0, end = 0, start_line = 0;
  for (int p = 0; p < t->paragraphs; p++) {
    int cur = -1;
    for (int k = t->starts[p]; k < t->starts[p + 1]; k++) {
      int w = t->words[k], at;
      if (cur < 0) {
        at = 0;
        cur = w;
      } else if (!bounded || (cur + 1 + w) * cw <= width + 0.01f) {
        at = cur + 1;
        cur += 1 + w;
      } else {
        line++;
        at = 0;
        cur = w;
      }
      if (index == from) {
        start = at;
        start_line = line;
      }
      if (index == to) end = at + w;
      index++;
    }
    line++;
  }
  bc_frame f = {start * cw, start_line * lh, (end - start) * cw, lh};
  return f;
}

static char *copy(const char *s) {
  size_t n = strlen(s) + 1;
  char *c = malloc(n);
  if (c == NULL) fail("out of memory", "");
  memcpy(c, s, n);
  return c;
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

static char *field_of(char **cursor, char separator) {
  char *start = *cursor;
  if (start == NULL || *start == '\0') return NULL;
  char *end = strchr(start, separator);
  if (end != NULL) {
    *end = '\0';
    *cursor = end + 1;
  } else {
    *cursor = start + strlen(start);
  }
  return start;
}

static bc_length length(const char *v) {
  bc_length l = {BC_POINTS, 0, 0};
  if (strcmp(v, "auto") == 0) {
    l.unit = BC_AUTO;
    return l;
  }
  if (strcmp(v, "fit") == 0) {
    l.unit = BC_FIT;
    return l;
  }
  char *end;
  l.value = strtof(v, &end);
  if (*end == '%') {
    l.unit = BC_PERCENT;
    l.offset = end[1] != '\0' ? strtof(end + 1, NULL) : 0;
  }
  return l;
}

static void edges(const char *v, bc_length out[4]) {
  static const int order[4] = {BC_TOP, BC_END, BC_BOTTOM, BC_START};
  char parts[4][16];
  if (sscanf(v, "%15[^,],%15[^,],%15[^,],%15s", parts[0], parts[1], parts[2], parts[3]) != 4) {
    snprintf(parts[0], sizeof parts[0], "%s", v);
    for (int k = 1; k < 4; k++) strcpy(parts[k], parts[0]);
  }
  for (int k = 0; k < 4; k++) out[order[k]] = length(parts[k]);
}

static void lengths(const char *v, float out[4]) {
  bc_length parsed[4];
  edges(v, parsed);
  for (int k = 0; k < 4; k++) out[k] = parsed[k].value;
}

static bc_align align(const char *v) {
  if (strcmp(v, "start") == 0) return BC_ALIGN_START;
  if (strcmp(v, "center") == 0) return BC_ALIGN_CENTER;
  if (strcmp(v, "end") == 0) return BC_ALIGN_END;
  return BC_STRETCH;
}

static bc_pack pack(const char *v) {
  if (strcmp(v, "center") == 0) return BC_PACK_CENTER;
  if (strcmp(v, "end") == 0) return BC_PACK_END;
  if (strcmp(v, "between") == 0) return BC_PACK_BETWEEN;
  return BC_PACK_START;
}

static void parse_text(Text *t, const char *value) {
  int paragraphs = 1, words = 1;
  for (const char *c = value; *c; c++) {
    paragraphs += *c == '/';
    words += *c == '.' || *c == '/';
  }
  t->words = malloc((size_t)words * sizeof *t->words);
  t->starts = malloc((size_t)(paragraphs + 1) * sizeof *t->starts);
  if (t->words == NULL || t->starts == NULL) fail("out of memory", "");
  t->paragraphs = paragraphs;
  t->starts[0] = 0;
  int n = 0, p = 0, number = 0;
  bool digits = false;
  for (const char *c = value;; c++) {
    if (*c >= '0' && *c <= '9') {
      number = number * 10 + (*c - '0');
      digits = true;
      continue;
    }
    if (digits) t->words[n++] = number;
    number = 0;
    digits = false;
    if (*c == '/' || *c == '\0') t->starts[++p] = n;
    if (*c == '\0') break;
  }
}

static bc_track *tracks(const char *v, int *count) {
  int n = 1;
  for (const char *c = v; *c; c++) n += *c == ',';
  bc_track *out = calloc((size_t)n, sizeof *out);
  if (out == NULL) fail("out of memory", "");
  const char *c = v;
  for (int k = 0; k < n; k++) {
    if (strncmp(c, "max", 3) == 0) {
      out[k].kind = BC_TRACK_MAX;
    } else {
      char *end;
      out[k].value = strtof(c, &end);
      out[k].kind = strncmp(end, "fr", 2) == 0 ? BC_TRACK_FR : BC_TRACK_POINTS;
    }
    const char *comma = strchr(c, ',');
    c = comma != NULL ? comma + 1 : c + strlen(c);
  }
  *count = n;
  return out;
}

static bc_op op_at(const char *v, int *width) {
  *width = 2;
  if (strncmp(v, "<=", 2) == 0) return BC_LE;
  if (strncmp(v, ">=", 2) == 0) return BC_GE;
  *width = 1;
  if (*v == '<') return BC_LT;
  if (*v == '>') return BC_GT;
  return BC_EQ;
}

static bc_operand side_operand(const char *v, float *value, float *factor) {
  *factor = 1;
  *value = 0;
  if (strncmp(v, "aw", 2) == 0 || strncmp(v, "ah", 2) == 0) {
    if (v[2] == '*') *factor = strtof(v + 3, NULL);
    return v[1] == 'w' ? BC_AVAILABLE_WIDTH : BC_AVAILABLE_HEIGHT;
  }
  *value = strtof(v, NULL);
  return BC_CONSTANT;
}

static bc_cond condition(const char *v) {
  bc_cond c;
  memset(&c, 0, sizeof c);
  if (strncmp(v, "mark:", 5) == 0 || strncmp(v, "!mark:", 6) == 0) {
    c.kind = BC_COND_MARK;
    c.negate = v[0] == '!';
    c.subject = atoi(strchr(v, ':') + 1);
    return c;
  }
  const char *o = strpbrk(v, "<>=");
  if (o == NULL) fail("bad condition ", v);
  int width;
  c.op = op_at(o, &width);
  float unused;
  if (strncmp(v, "sb", 2) == 0) {
    c.kind = BC_COND_ENV;
    c.subject = 0;
  } else {
    c.kind = BC_COND_SIZE;
    c.left = side_operand(v, &unused, &unused);
  }
  c.right = side_operand(o + width, &c.value, &c.factor);
  return c;
}

static bc_prop prop_named(const char *v) {
  static const char *const names[] = {"w", "h", "minw", "maxw", "minh", "maxh", "x", "y", "r", "b", "cx", "cy", "bl"};
  for (int k = 0; k < 13; k++) {
    if (strcmp(v, names[k]) == 0) return (bc_prop)k;
  }
  fail("bad property name ", v);
  return BC_P_W;
}

static bc_var var_named(const char *v) {
  static const char *const names[] = {"l", "t", "r", "b", "w", "h", "cx", "cy"};
  for (int k = 0; k < 8; k++) {
    if (strcmp(v, names[k]) == 0) return (bc_var)k;
  }
  fail("bad variable name ", v);
  return BC_V_L;
}

static bool has_letter(const char *v) {
  for (; *v; v++) {
    if ((*v >= 'a' && *v <= 'z') || *v == '$') return true;
  }
  return false;
}

static void split_term(char *term, float *coef, char **operand) {
  float sign = 1;
  if (*term == '-') {
    sign = -1;
    term++;
  }
  char *star = strchr(term, '*');
  if (star != NULL) {
    *star = '\0';
    *coef = sign * strtof(term, NULL);
    *operand = star + 1;
  } else if (has_letter(term)) {
    *coef = sign;
    *operand = term;
  } else {
    *coef = sign * strtof(term, NULL);
    *operand = NULL;
  }
}

static int ref_terms(char *expr, bc_term *terms, float *offset) {
  int count = 0;
  *offset = 0;
  for (char *term; (term = field_of(&expr, '+')) != NULL;) {
    float coef;
    char *operand;
    split_term(term, &coef, &operand);
    if (operand == NULL) {
      *offset += coef;
      continue;
    }
    if (count == 4) fail("too many terms ", term);
    char *dot = strchr(operand, '.');
    if (dot == NULL) fail("bad operand ", operand);
    *dot = '\0';
    terms[count].node = operand[0] == 'p' ? BC_PARENT : atoi(operand);
    terms[count].prop = prop_named(dot + 1);
    terms[count].factor = coef;
    count++;
  }
  return count;
}

static void add_refs(bc_tree *tree, const Scenario *sc, int i) {
  char *all = copy(sc->nodes[i].refs), *cursor = all;
  for (char *one; (one = field_of(&cursor, ';')) != NULL;) {
    char *colon = strchr(one, ':');
    if (colon == NULL) fail("bad reference ", one);
    *colon = '\0';
    bc_term terms[4];
    float offset;
    int count = ref_terms(colon + 1, terms, &offset);
    if (bc_ref(tree, i, prop_named(one), terms, count, offset) != BC_OK) fail("reference refused in ", sc->name);
  }
  free(all);
}

typedef struct {
  int container;
  char names[FREE_NAMES][16];
  int count;
} FreeNames;

static int free_index(FreeNames *names, const char *name) {
  for (int k = 0; k < names->count; k++) {
    if (strcmp(names->names[k], name) == 0) return k;
  }
  if (names->count == FREE_NAMES) fail("too many free variables ", name);
  snprintf(names->names[names->count], sizeof names->names[0], "%s", name);
  return names->count++;
}

static int rel_side(char *expr, double sign, bc_sterm *terms, int count, double *constant, FreeNames *names) {
  for (char *term; (term = field_of(&expr, '+')) != NULL;) {
    float coef;
    char *operand;
    split_term(term, &coef, &operand);
    if (operand == NULL) {
      *constant += sign * coef;
      continue;
    }
    if (count == 8) fail("too many solver terms ", term);
    bc_sterm *s = &terms[count++];
    s->coef = sign * coef;
    if (operand[0] == '$') {
      s->var = BC_V_FREE;
      s->free = free_index(names, operand + 1);
      s->node = -1;
      continue;
    }
    char *dot = strchr(operand, '.');
    if (dot == NULL) fail("bad solver operand ", operand);
    *dot = '\0';
    s->node = atoi(operand);
    s->var = var_named(dot + 1);
    s->free = 0;
  }
  return count;
}

static double strength_named(const char *v) {
  if (strcmp(v, "required") == 0) return SV_REQUIRED;
  if (strcmp(v, "strong") == 0) return SV_STRONG;
  if (strcmp(v, "medium") == 0) return SV_MEDIUM;
  return SV_WEAK;
}

static void add_relations(bc_tree *tree, const Scenario *sc) {
  if (sc->nrels == 0) return;
  FreeNames *names = malloc((size_t)sc->nrels * sizeof *names);
  if (names == NULL) fail("out of memory", "");
  int containers = 0;
  for (int r = 0; r < sc->nrels; r++) {
    char *line = copy(sc->rels[r].line), *cursor = line;
    char *fields[4];
    int n = 0;
    for (char *f; n < 4 && (f = field_of(&cursor, ' ')) != NULL;) fields[n++] = f;
    if (n != 4) fail("bad relation ", sc->rels[r].line);
    int container = sc->rels[r].container;
    FreeNames *names_of = NULL;
    for (int k = 0; k < containers; k++) {
      if (names[k].container == container) names_of = &names[k];
    }
    if (names_of == NULL) {
      names_of = &names[containers++];
      names_of->container = container;
      names_of->count = 0;
    }
    bc_sterm terms[8];
    double constant = 0;
    int count = rel_side(fields[0], 1, terms, 0, &constant, names_of);
    count = rel_side(fields[2], -1, terms, count, &constant, names_of);
    int op = strcmp(fields[1], "<=") == 0 ? -1 : strcmp(fields[1], ">=") == 0 ? 1 : 0;
    bc_relation(tree, container, terms, count, constant, op, strength_named(fields[3]));
    free(line);
  }
  for (int k = 0; k < containers; k++) bc_free_vars(tree, names[k].container, names[k].count);
  free(names);
}

static void add_node(Scenario *sc, char *line) {
  if (sc->count == sc->capacity) {
    sc->capacity = sc->capacity > 0 ? 2 * sc->capacity : 64;
    sc->nodes = realloc(sc->nodes, (size_t)sc->capacity * sizeof *sc->nodes);
    sc->texts = realloc(sc->texts, (size_t)sc->capacity * sizeof *sc->texts);
    if (sc->nodes == NULL || sc->texts == NULL) fail("out of memory", "");
  }
  int index = sc->count++;
  Spec *spec = &sc->nodes[index];
  memset(spec, 0, sizeof *spec);
  spec->first = spec->last = spec->next = -1;
  spec->style = bc_default_style();
  char *cursor = line, *field = field_of(&cursor, ' ');
  spec->parent = atoi(field);
  spec->text = strcmp(field_of(&cursor, ' '), "text") == 0;
  bc_style *s = &spec->style;
  Text text;
  memset(&text, 0, sizeof text);
  while ((field = field_of(&cursor, ' ')) != NULL) {
    char *value = strchr(field, '=');
    if (value == NULL) fail("bad property ", field);
    *value++ = '\0';
    if (strcmp(field, "dir") == 0) s->direction = strcmp(value, "row") == 0 ? BC_ROW : BC_COLUMN;
    else if (strcmp(field, "grow") == 0) s->grow = strtof(value, NULL);
    else if (strcmp(field, "shrink") == 0) s->shrink = strtof(value, NULL);
    else if (strcmp(field, "basis") == 0) s->basis = length(value);
    else if (strcmp(field, "w") == 0) s->size[BC_X] = length(value);
    else if (strcmp(field, "h") == 0) s->size[BC_Y] = length(value);
    else if (strcmp(field, "minw") == 0) s->min[BC_X] = length(value);
    else if (strcmp(field, "minh") == 0) s->min[BC_Y] = length(value);
    else if (strcmp(field, "maxw") == 0) s->max[BC_X] = length(value);
    else if (strcmp(field, "maxh") == 0) s->max[BC_Y] = length(value);
    else if (strcmp(field, "ai") == 0) spec->items = align(value);
    else if (strcmp(field, "as") == 0) {
      spec->has_self = true;
      spec->self = align(value);
    } else if (strcmp(field, "jc") == 0) s->pack = pack(value);
    else if (strcmp(field, "m") == 0) lengths(value, s->margin);
    else if (strcmp(field, "p") == 0) lengths(value, s->padding);
    else if (strcmp(field, "ins") == 0) edges(value, s->inset);
    else if (strcmp(field, "gap") == 0) s->gap = strtof(value, NULL);
    else if (strcmp(field, "ar") == 0) s->ratio = strtof(value, NULL);
    else if (strcmp(field, "armax") == 0) s->ratio_max = strtof(value, NULL);
    else if (strcmp(field, "pos") == 0) s->overlay = strcmp(value, "abs") == 0;
    else if (strcmp(field, "t") == 0) parse_text(&text, value);
    else if (strcmp(field, "lines") == 0) text.max_lines = atoi(value);
    else if (strcmp(field, "wrap") == 0) s->wrap = true;
    else if (strcmp(field, "grid") == 0) {
      s->kind = BC_GRID;
      spec->tracks = tracks(value, &s->ntracks);
      s->tracks = spec->tracks;
    } else if (strcmp(field, "cell") == 0) {
      if (sscanf(value, "%d.%d", &s->row, &s->column) != 2) fail("bad cell ", value);
    } else if (strcmp(field, "alt") == 0) s->kind = BC_ALT;
    else if (strcmp(field, "solve") == 0) s->kind = BC_SOLVE;
    else if (strcmp(field, "fit") == 0) s->fit = strtof(value, NULL);
    else if (strcmp(field, "trail") == 0) s->trail = atoi(value);
    else if (strcmp(field, "tgap") == 0) s->trail_gap = strtof(value, NULL);
    else if (strcmp(field, "trule") == 0) s->trail_rule = strcmp(value, "rtl") == 0 ? BC_TRAIL_BELOW_IF_RTL : BC_TRAIL_BELOW_IF_DIRECTIONS_DIFFER;
    else if (strcmp(field, "tdir") == 0) text.rtl = strcmp(value, "rtl") == 0;
    else if (strcmp(field, "ref") == 0) spec->refs = copy(value);
    else if (strcmp(field, "when") == 0) s->when = condition(value);
    else if (strcmp(field, "anchor") == 0) s->anchor = atoi(value);
    else if (strcmp(field, "ax") == 0) s->anchor_x = align(value);
    else if (strcmp(field, "ay") == 0) s->anchor_y = strcmp(value, "below") == 0 ? BC_BELOW : strcmp(value, "auto") == 0 ? BC_EITHER : BC_ABOVE;
    else if (strcmp(field, "range") == 0) {
      if (sscanf(value, "%d-%d", &s->range_from, &s->range_to) != 2) fail("bad range ", value);
    } else if (strcmp(field, "clamp") == 0) s->clamp = true;
    else if (strcmp(field, "mark") == 0) s->mark = true;
    else fail("unknown property ", field);
  }
  sc->texts[index] = text;
  if (spec->parent >= 0) {
    Spec *parent = &sc->nodes[spec->parent];
    if (parent->last >= 0) sc->nodes[parent->last].next = index;
    else parent->first = index;
    parent->last = index;
  }
}

static void add_expect(Scenario *sc, char *line) {
  char *cursor = line, *kind = field_of(&cursor, ' '), *node = field_of(&cursor, ' ');
  if (node == NULL) fail("bad expectation ", line);
  sc->expects = grow(sc->expects, &sc->cap_expects, sc->nexpects + 1, sizeof *sc->expects);
  ExpectLine *x = &sc->expects[sc->nexpects++];
  snprintf(x->kind, sizeof x->kind, "%s", kind);
  x->e.node = atoi(node);
  x->e.hidden = strncmp(cursor, "hidden", 6) == 0;
  x->e.x = x->e.y = x->e.w = x->e.h = 0;
  if (!x->e.hidden && sscanf(cursor, "%ld %ld %ld %ld", &x->e.x, &x->e.y, &x->e.w, &x->e.h) != 4) fail("bad expectation ", line);
}

static void begin(Scenario *sc, const char *line) {
  memset(sc, 0, sizeof *sc);
  char width[16], mode[16], minimum[16], height[16] = "max";
  if (sscanf(line + 9, "%63s %15s %15s %15s %15s", sc->name, width, mode, minimum, height) < 3) fail("bad scenario line ", line);
  sc->width = strcmp(width, "max") == 0 ? INFINITY : strtof(width, NULL);
  sc->height = strcmp(height, "max") == 0 ? INFINITY : strtof(height, NULL);
}

static void resolve_alignment(Scenario *sc) {
  for (int i = 0; i < sc->count; i++) {
    Spec *spec = &sc->nodes[i];
    spec->style.align = spec->has_self ? spec->self : spec->parent >= 0 ? sc->nodes[spec->parent].items : BC_STRETCH;
  }
}

static int load(char *data, Scenario **out) {
  Scenario *list = NULL;
  int count = 0, capacity = 0;
  for (char *line = data, *next; line != NULL; line = next) {
    next = strchr(line, '\n');
    if (next != NULL) *next++ = '\0';
    size_t len = strlen(line);
    if (len > 0 && line[len - 1] == '\r') line[--len] = '\0';
    if (len == 0 || line[0] == '#') continue;
    if (strncmp(line, "scenario ", 9) == 0) {
      list = grow(list, &capacity, count + 1, sizeof *list);
      begin(&list[count++], line);
      continue;
    }
    if (count == 0) fail("line before the first scenario: ", line);
    Scenario *sc = &list[count - 1];
    if (strncmp(line, "expect", 6) == 0) {
      add_expect(sc, line);
    } else if (strncmp(line, "env ", 4) == 0) {
      char key[16];
      float value;
      if (sscanf(line + 4, "%15s %f", key, &value) == 2 && strcmp(key, "sb") == 0) sc->env[0] = value;
    } else if (strncmp(line, "rel ", 4) == 0) {
      sc->rels = grow(sc->rels, &sc->cap_rels, sc->nrels + 1, sizeof *sc->rels);
      char *rest;
      sc->rels[sc->nrels].container = (int)strtol(line + 4, &rest, 10);
      sc->rels[sc->nrels].line = copy(rest + 1);
      sc->nrels++;
    } else {
      add_node(sc, line);
    }
  }
  for (int k = 0; k < count; k++) resolve_alignment(&list[k]);
  *out = list;
  return count;
}

static bc_style mode_style(bc_style s, Mode mode) {
  s.longest = mode == MODE_FIT;
  if (mode == MODE_FIT && s.basis.unit == BC_AUTO) s.basis.unit = BC_FIT;
  if (mode == MODE_CSS && s.basis.unit == BC_FIT) s.basis.unit = BC_AUTO;
  return s;
}

static bc_tree *build(Scenario *sc, Mode mode) {
  bc_tree *tree = bc_new(measure_node, range_of, sc->count);
  if (tree == NULL) fail("out of memory", "");
  bc_set_env(tree, 0, sc->env[0]);
  for (int i = 0; i < sc->count; i++) {
    bc_style style = sc->nodes[i].text ? mode_style(sc->nodes[i].style, mode) : sc->nodes[i].style;
    if (bc_add(tree, sc->nodes[i].parent, &style, sc->nodes[i].text ? &sc->texts[i] : NULL) != i) fail("nodes must be listed in depth-first order in ", sc->name);
  }
  for (int i = 0; i < sc->count; i++) {
    if (sc->nodes[i].refs != NULL) add_refs(tree, sc, i);
  }
  add_relations(tree, sc);
  return tree;
}

static void frames(const Scenario *sc, const bc_tree *tree, Frame *out) {
  float *ax = malloc((size_t)sc->count * sizeof *ax), *ay = malloc((size_t)sc->count * sizeof *ay);
  if (ax == NULL || ay == NULL) fail("out of memory", "");
  for (int i = 0; i < sc->count; i++) {
    bc_frame f = bc_frame_of(tree, i);
    float x = f.x, y = f.y;
    int parent = sc->nodes[i].parent;
    if (parent >= 0) {
      x += ax[parent];
      y += ay[parent];
    }
    ax[i] = x;
    ay[i] = y;
    out[i].x = lroundf(x);
    out[i].y = lroundf(y);
    out[i].w = lroundf(f.width);
    out[i].h = lroundf(f.height);
    out[i].hidden = bc_hidden(tree, i);
  }
  free(ax);
  free(ay);
}

static const Expect *expect_of(const Scenario *sc, const char *kind, int node) {
  for (int k = 0; k < sc->nexpects; k++) {
    if (sc->expects[k].e.node == node && strcmp(sc->expects[k].kind, kind) == 0) return &sc->expects[k].e;
  }
  return NULL;
}

static bool expected(const Scenario *sc, Mode mode, bool rtl, int node, Expect *out) {
  char moded[32], moded_rtl[32];
  snprintf(moded, sizeof moded, "expect-%s", MODES[mode]);
  snprintf(moded_rtl, sizeof moded_rtl, "expect-%s-rtl", MODES[mode]);
  const Expect *e = rtl ? expect_of(sc, moded_rtl, node) : NULL;
  if (e != NULL) {
    *out = *e;
    return true;
  }
  const Expect *ltr = expect_of(sc, moded, node);
  if (rtl && ltr == NULL && (e = expect_of(sc, "expect-rtl", node)) != NULL) {
    *out = *e;
    return true;
  }
  if (ltr == NULL) ltr = expect_of(sc, "expect", node);
  if (ltr == NULL) return false;
  *out = *ltr;
  if (rtl && !ltr->hidden) {
    const Expect *root = expect_of(sc, moded, 0);
    if (root == NULL) root = expect_of(sc, "expect", 0);
    out->x = root->w - ltr->x - ltr->w;
  }
  return true;
}

static void check_record(Scenario *sc, Mode mode, bool rtl) {
  bc_tree *tree = build(sc, mode);
  bc_result result = bc_layout(tree, 0, sc->width, sc->height, rtl);
  Frame *got = malloc((size_t)sc->count * sizeof *got);
  if (got == NULL) fail("out of memory", "");
  frames(sc, tree, got);
  char detail[4096] = "";
  size_t used = 0;
  int bad = 0;
  for (int i = 0; i < sc->count; i++) {
    Expect e;
    if (!expected(sc, mode, rtl, i, &e)) continue;
    const Frame *g = &got[i];
    bool same = e.hidden ? g->hidden : !g->hidden && g->x == e.x && g->y == e.y && g->w == e.w && g->h == e.h;
    if (same) continue;
    bad++;
    if (used < sizeof detail - 128) {
      used += (size_t)snprintf(detail + used, sizeof detail - used, "; node %d expected %s%ld %ld %ld %ld got %s%ld %ld %ld %ld", i, e.hidden ? "hidden " : "", e.x, e.y, e.w, e.h, g->hidden ? "hidden " : "", g->x, g->y, g->w, g->h);
    }
  }
  check(result == BC_OK && bad == 0, "record %s %s %s%s%s", sc->name, MODES[mode], rtl ? "rtl" : "ltr", result != BC_OK ? "; layout refused" : "", detail);
  free(got);
  bc_free(tree);
}

static int compare_doubles(const void *a, const void *b) {
  double x = *(const double *)a, y = *(const double *)b;
  return (x > y) - (x < y);
}

static uint64_t hash_frames(const Frame *fs, int n) {
  uint64_t h = 14695981039346656037ULL;
  for (int i = 0; i < n; i++) {
    long values[4] = {fs[i].x, fs[i].y, fs[i].w, fs[i].h};
    for (int v = 0; v < 4; v++) {
      uint32_t bits = (uint32_t)(int32_t)values[v];
      for (int b = 0; b < 4; b++) {
        h ^= (bits >> (8 * b)) & 0xff;
        h *= 1099511628211ULL;
      }
    }
  }
  return h;
}

typedef struct {
  char *text;
  size_t length, capacity;
  int nodes;
} Writer;

static void emit(Writer *w, const char *format, ...) {
  va_list args;
  va_start(args, format);
  int needed = vsnprintf(NULL, 0, format, args);
  va_end(args);
  if (w->length + (size_t)needed + 2 > w->capacity) {
    w->capacity = 2 * (w->length + (size_t)needed + 2);
    w->text = realloc(w->text, w->capacity);
    if (w->text == NULL) fail("out of memory", "");
  }
  va_start(args, format);
  vsnprintf(w->text + w->length, (size_t)needed + 1, format, args);
  va_end(args);
  w->length += (size_t)needed;
  w->text[w->length++] = '\n';
  w->text[w->length] = '\0';
}

static int box(Writer *w, int parent, const char *props) {
  emit(w, "%d box %s", parent, props);
  return w->nodes++;
}

static int chain(Writer *w, int parent, const char *direction) {
  char props[64];
  snprintf(props, sizeof props, "dir=%s grow=1 shrink=1 m=10", direction);
  int link = box(w, parent, props);
  emit(w, "%d text t=1 grow=1 shrink=1 minw=20 maxw=20 minh=20 maxh=20 m=10", parent);
  w->nodes++;
  box(w, parent, "w=20 h=20 m=10");
  return link;
}

static void deep(Writer *w, int depth) {
  emit(w, "scenario deep%d max whole auto", depth);
  int parent = box(w, -1, "dir=row shrink=1");
  for (int d = 0; d < depth; d++) {
    int next = box(w, parent, "dir=row grow=1 shrink=1 m=10");
    box(w, parent, "dir=row grow=1 shrink=1 m=10");
    box(w, parent, "dir=row grow=1 shrink=1 m=10");
    parent = next;
  }
}

static void deep_rows(Writer *w, const char *kind, int depth, int free) {
  int width = CORE + 100 * depth + free;
  char props[64];
  emit(w, "scenario %s%d %d whole zero", kind, depth, width);
  snprintf(props, sizeof props, "dir=row w=%d", width);
  int parent = box(w, -1, props);
  for (int d = 0; d < depth; d++) parent = chain(w, parent, "row");
  snprintf(props, sizeof props, "w=%d h=20", CORE);
  box(w, parent, props);
}

static void deep_alternating(Writer *w, int depth) {
  int width = CORE, height = CORE;
  for (int d = depth - 2; d >= 0; d--) {
    if (d % 2 == 0) {
      width = width + 20 > 40 ? width + 20 : 40;
      height += 100;
    } else {
      width += 100;
      height = height + 20 > 40 ? height + 20 : 40;
    }
  }
  width += 100 + FREE;
  height = (height + 20 > 40 ? height + 20 : 40) + FREE;
  char props[64];
  emit(w, "scenario deepalt%d %d whole zero %d", depth, width, height);
  snprintf(props, sizeof props, "dir=row w=%d h=%d", width, height);
  int parent = box(w, -1, props);
  for (int d = 0; d < depth; d++) parent = chain(w, parent, d % 2 == 0 ? "column" : "row");
  snprintf(props, sizeof props, "w=%d h=%d", CORE, CORE);
  box(w, parent, props);
}

static void deep_grid(Writer *w, int depth) {
  int width = 44 * depth + FREE;
  char props[64];
  emit(w, "scenario deepgrid%d %d whole zero", depth, width);
  snprintf(props, sizeof props, "w=%d", width);
  int parent = box(w, -1, props);
  for (int d = 0; d < depth; d++) {
    int grid = box(w, parent, "grid=max,1fr gap=4 cell=0.1");
    emit(w, "%d text t=5 lines=1 cell=0.0", grid);
    w->nodes++;
    parent = grid;
  }
}

static void deep_solve(Writer *w, int depth) {
  int width = 40 * depth + FREE;
  char props[64];
  emit(w, "scenario deepsolve%d %d whole zero", depth, width);
  snprintf(props, sizeof props, "solve=1 w=%d", width);
  int parent = box(w, -1, props);
  Writer rels = {NULL, 0, 0, 0};
  for (int d = 0; d < depth; d++) {
    int inner = d + 1 < depth ? box(w, parent, "solve=1") : box(w, parent, "");
    int side = box(w, parent, "w=20 h=20");
    emit(&rels, "rel %d %d.l = 10 required", parent, inner);
    emit(&rels, "rel %d %d.t = 10 required", parent, inner);
    emit(&rels, "rel %d %d.t = 10 required", parent, side);
    emit(&rels, "rel %d %d.l >= %d.r+10 required", parent, side, inner);
    emit(&rels, "rel %d %d.w = %d.w+-40 strong", parent, inner, parent);
    parent = inner;
  }
  emit(w, "%s", rels.text);
  free(rels.text);
}

static void hostile(Scenario *sc, Mode mode, double frame_ms, uint64_t expected_hash) {
  double times[RUNS], spent = 0;
  int n = 0;
  uint64_t hash = 0;
  bc_result result = BC_OK;
  while (n == 0 || (spent < RUN_US && n < RUNS)) {
    bc_tree *tree = build(sc, mode);
    double t0 = now_us();
    result = bc_layout(tree, 0, sc->width, sc->height, false);
    times[n] = now_us() - t0;
    spent += times[n];
    if (n == 0) {
      Frame *got = malloc((size_t)sc->count * sizeof *got);
      if (got == NULL) fail("out of memory", "");
      frames(sc, tree, got);
      hash = hash_frames(got, sc->count);
      free(got);
    }
    bc_free(tree);
    n++;
  }
  qsort(times, (size_t)n, sizeof *times, compare_doubles);
  double median = times[n / 2] / 1000;
  if (frame_ms > 0) {
    check(result == BC_OK && median <= frame_ms, "hostile %s %s layout %.3f ms, median of %d, within %.1f ms", sc->name, MODES[mode], median, n, frame_ms);
  } else {
    check(result == BC_OK, "hostile %s %s layout %.3f ms, median of %d", sc->name, MODES[mode], median, n);
  }
  check(hash == expected_hash, "hostile %s %s frames %016llx, expected %016llx", sc->name, MODES[mode], (unsigned long long)hash, (unsigned long long)expected_hash);
}

typedef struct {
  const char *name;
  uint64_t hash;
} Hash;

static const Hash HASHES[] = {
    {"deep50", 0x782c0e875b533f2bULL},
    {"deep100", 0xe7a8583effe14537ULL},
    {"deep200", 0x689f4057b5008ae9ULL},
    {"deepgrow50", 0x2881330fb74042edULL},
    {"deepgrow100", 0xdfb494aec45231d1ULL},
    {"deepgrow200", 0x6266c29f77dba3f0ULL},
    {"deepshrink50", 0x19cbaf6966951787ULL},
    {"deepshrink100", 0x24979c4ed959d39dULL},
    {"deepshrink200", 0xb28f7e2f3e3afa0bULL},
    {"deepalt50", 0x3d9e6d847a50972fULL},
    {"deepalt100", 0x98507bd25c7fa2ccULL},
    {"deepalt200", 0x14793af8e1a7b5cdULL},
    {"deepgrid50", 0x1d3e5b1ea1ebaee3ULL},
    {"deepgrid100", 0xbea8177fcdb80838ULL},
    {"deepgrid200", 0x8c2938a0211ad2b5ULL},
    {"deepsolve50", 0xe4876c6ed2299b1dULL},
    {"deepsolve100", 0x1ea0b110248c7920ULL},
    {"deepsolve200", 0x973d6ac3bfe2525fULL},
};

static uint64_t hash_named(const char *name) {
  for (size_t k = 0; k < sizeof HASHES / sizeof HASHES[0]; k++) {
    if (strcmp(HASHES[k].name, name) == 0) return HASHES[k].hash;
  }
  return 0;
}

static void hostile_trees(double frame_ms) {
  static const int depths[] = {50, 100, 200};
  Writer w = {NULL, 0, 0, 0};
  for (int k = 0; k < 3; k++) {
    int depth = depths[k];
    w.nodes = 0;
    deep(&w, depth);
    w.nodes = 0;
    deep_rows(&w, "deepgrow", depth, FREE);
    w.nodes = 0;
    deep_rows(&w, "deepshrink", depth, -FREE);
    w.nodes = 0;
    deep_alternating(&w, depth);
    w.nodes = 0;
    deep_grid(&w, depth);
    w.nodes = 0;
    deep_solve(&w, depth);
  }
  Scenario *list;
  int count = load(w.text, &list);
  for (int k = 0; k < count; k++) {
    for (int mode = MODE_CSS; mode <= MODE_FIT; mode++) hostile(&list[k], (Mode)mode, frame_ms, hash_named(list[k].name));
  }
}

static void wall(void) {
  enum { LEVELS = 9, STATIONS = 40 };
  double gap = 0.03, sum = 0, t0 = now_us();
  int refused = 0;
  sv_solver *s = sv_new(LEVELS * STATIONS);
  if (s == NULL) fail("out of memory", "");
  int line[LEVELS][STATIONS];
  double drawn[LEVELS][STATIONS];
  bool held[LEVELS][STATIONS];
  for (int l = 0; l < LEVELS; l++) {
    for (int k = 0; k < STATIONS; k++) {
      line[l][k] = sv_var(s);
      drawn[l][k] = 0.004 * l + 0.002 * sin(1.7 * l + 0.9 * k);
      held[l][k] = false;
    }
  }
  double one = 1;
  for (int l = 0; l < LEVELS; l++) {
    for (int k = 0; k < STATIONS; k++) {
      int v = line[l][k];
      if (!held[l][k]) {
        held[l][k] = true;
        sv_add(s, 1, &v, &one, 0, 0, SV_WEAK);
      }
      refused += sv_add(s, 1, &v, &one, 0, 1, SV_REQUIRED) != 0;
      if (l == 0) {
        refused += sv_add(s, 1, &v, &one, drawn[0][k] - gap, 1, SV_STRONG) != 0;
        continue;
      }
      bool odd = l % 2 == 1;
      for (int side = 0; side < 2; side++) {
        int j = odd == (side == 0) ? k : k - 1;
        if (j < 0 || j + 1 >= STATIONS) continue;
        int pair = side == 0 ? l - 1 : l, single = side == 0 ? l : l - 1;
        for (int q = 0; q < 2; q++) {
          if (!held[pair][j + q]) {
            held[pair][j + q] = true;
            int hv = line[pair][j + q];
            sv_add(s, 1, &hv, &one, 0, 0, SV_WEAK);
          }
        }
        int vars[3] = {line[single][k], line[pair][j], line[pair][j + 1]};
        double sign = side == 0 ? 1 : -1;
        double coefs[3] = {sign, -0.5 * sign, -0.5 * sign};
        double constant = sign * (drawn[single][k] - 0.5 * (drawn[pair][j] + drawn[pair][j + 1])) - gap;
        refused += sv_add(s, 3, vars, coefs, constant, 1, SV_STRONG) != 0;
      }
    }
  }
  sv_update(s);
  for (int l = 0; l < LEVELS; l++) {
    for (int k = 0; k < STATIONS; k++) sum += sv_value(s, line[l][k]);
  }
  sv_free(s);
  double ms = (now_us() - t0) / 1000;
  check(fabs(sum - 48.236825794) < 0.0001 && refused == 0, "Kiwi's wall: sum %.6f, 48.236826 expected; %d refused; %.2f ms", sum, refused, ms);
}

static void solver_errors(void) {
  sv_solver *s = sv_new(1);
  if (s == NULL) fail("out of memory", "");
  int v = sv_var(s);
  double one = 1;
  int first = sv_add(s, 1, &v, &one, -10, 0, SV_REQUIRED);
  int conflict = sv_add(s, 1, &v, &one, -20, 0, SV_REQUIRED);
  sv_update(s);
  double value = sv_value(s, v);
  sv_free(s);
  check(first == 0 && conflict == -1 && value == 10, "an unsatisfiable constraint refused at the C boundary, the solver kept: %d %d %g", first, conflict, value);
}

int main(int argc, char **argv) {
  if (argc < 2) {
    fprintf(stderr, "usage: %s <records> [frame ms]\n", argv[0]);
    return 2;
  }
  double frame_ms = argc > 2 ? strtod(argv[2], NULL) : 0;
  Scenario *records;
  int count = load(read_file(argv[1]), &records);
  for (int k = 0; k < count; k++) {
    for (int mode = MODE_CSS; mode <= MODE_FIT; mode++) {
      check_record(&records[k], (Mode)mode, false);
      check_record(&records[k], (Mode)mode, true);
    }
  }
  hostile_trees(frame_ms);
  wall();
  solver_errors();
  printf("%s: %d failed\n", g_failures == 0 ? "PASS" : "FAIL", g_failures);
  return g_failures == 0 ? 0 : 1;
}
