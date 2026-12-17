#include <math.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "sxlayout.h"

#define CHAR_WIDTH 8.0f
#define LINE_HEIGHT 20.0f
#define BASELINE 15.0f
#define TEXTS 8
#define WORDS 8

typedef struct {
  int words[WORDS];
  int count, max_lines;
  bool rtl;
} Text;

static Text g_texts[TEXTS];
static int g_calls = 0;
static int g_failures = 0;

static void check(bool ok, const char *format, ...) {
  va_list args;
  va_start(args, format);
  printf("%s ", ok ? "PASS" : "FAIL");
  vprintf(format, args);
  printf("\n");
  va_end(args);
  if (!ok) g_failures++;
}

static void set_text(int64_t id, const char *words, int max_lines, bool rtl) {
  Text *t = &g_texts[id];
  t->count = 0;
  t->max_lines = max_lines;
  t->rtl = rtl;
  for (const char *c = words; *c && t->count < WORDS;) {
    t->words[t->count++] = (int)strtol(c, (char **)&c, 10);
    if (*c == '.') c++;
  }
}

static float lay(const Text *t, bool bounded, float width, int *lines, float *last) {
  int cur = -1;
  float longest = 0;
  *lines = 0;
  for (int k = 0; k < t->count; k++) {
    int w = t->words[k];
    if (cur < 0) {
      cur = w;
    } else if (!bounded || (cur + 1 + w) * CHAR_WIDTH <= width + 0.01f) {
      cur += 1 + w;
    } else {
      (*lines)++;
      longest = fmaxf(longest, cur * CHAR_WIDTH);
      cur = w;
    }
  }
  (*lines)++;
  *last = (cur < 0 ? 0 : cur) * CHAR_WIDTH;
  longest = fmaxf(longest, *last);
  if (t->max_lines > 0 && *lines > t->max_lines) {
    *lines = t->max_lines;
    if (bounded) longest = width;
  }
  return longest;
}

static SxlTextMetrics measure(void *ctx, int64_t id, float width, SxlWidthMode mode, float scale, SxlDirection direction) {
  (void)ctx;
  (void)scale;
  (void)direction;
  g_calls++;
  const Text *t = &g_texts[id];
  int lines, unused_lines;
  float last, unused_last;
  bool bounded = mode != SXL_UNBOUNDED;
  float longest = lay(t, bounded, width, &lines, &last);
  float max_content = lay(t, false, width, &unused_lines, &unused_last);
  SxlTextMetrics m;
  m.width = mode == SXL_UNBOUNDED ? max_content : mode == SXL_EXACTLY ? width : fminf(max_content, width);
  m.height = lines * LINE_HEIGHT;
  m.firstBaseline = BASELINE;
  m.lastBaseline = BASELINE + LINE_HEIGHT * (float)(lines - 1);
  m.lastLineEnd = last;
  m.longestLine = bounded ? fminf(longest, width) : longest;
  m.lineCount = lines;
  m.direction = t->rtl ? SXL_RTL : SXL_LTR;
  return m;
}

static SxlValue points(float value) {
  SxlValue v = {SXL_POINTS, value};
  return v;
}

static bool frame_is(SxlTree *tree, SxlNode node, float x, float y, float w, float h) {
  SxlFrame f;
  if (sxl_frame(tree, node, &f) != SXL_OK) return false;
  bool same = f.x == x && f.y == y && f.width == w && f.height == h;
  if (!same) printf("  node %u: %g %g %g %g, expected %g %g %g %g\n", node, f.x, f.y, f.width, f.height, x, y, w, h);
  return same;
}

static SxlTree *bubble(SxlTextWidth mode) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  set_text(3, "5", 1, false);
  set_text(5, "10.8.12", 0, false);
  sxl_box(tree, 100);
  sxl_box(tree, 101);
  sxl_box(tree, 102);
  sxl_text(tree, 103, 3);
  sxl_box(tree, 104);
  sxl_text(tree, 105, 5);
  sxl_box(tree, 106);
  sxl_style_value(tree, 100, SXL_S_WIDTH, SXL_EDGE_ALL, points(300));
  sxl_style_enum(tree, 100, SXL_S_ALIGN_ITEMS, SXL_ALIGN_START);
  sxl_style_value(tree, 101, SXL_S_MAX_WIDTH, SXL_EDGE_ALL, points(240));
  sxl_style_value(tree, 102, SXL_S_PADDING, SXL_EDGE_VERTICAL, points(6));
  sxl_style_value(tree, 102, SXL_S_PADDING, SXL_EDGE_HORIZONTAL, points(12));
  sxl_style_value(tree, 104, SXL_S_PADDING, SXL_EDGE_VERTICAL, points(7));
  sxl_style_value(tree, 104, SXL_S_PADDING, SXL_EDGE_HORIZONTAL, points(12));
  sxl_style_value(tree, 106, SXL_S_HEIGHT, SXL_EDGE_ALL, points(1));
  sxl_style_enum(tree, 103, SXL_S_TEXT_WIDTH, mode);
  sxl_style_enum(tree, 105, SXL_S_TEXT_WIDTH, mode);
  SxlNode root[] = {101}, column[] = {102, 104, 106}, header[] = {103}, body[] = {105};
  sxl_set_children(tree, 100, root, 1);
  sxl_set_children(tree, 101, column, 3);
  sxl_set_children(tree, 102, header, 1);
  sxl_set_children(tree, 104, body, 1);
  return tree;
}

static void text_widths(void) {
  SxlTree *fit = bubble(SXL_TEXT_FIT);
  SxlResult result = sxl_layout(fit, 100, 300, INFINITY, SXL_LTR);
  bool frames = frame_is(fit, 101, 0, 0, 176, 87) && frame_is(fit, 103, 12, 6, 152, 20) && frame_is(fit, 104, 0, 32, 176, 54) && frame_is(fit, 105, 12, 7, 152, 40);
  check(result == SXL_OK && frames, "fit mode: the bubble of record I1 as wide as its longest line");
  SxlTree *css = bubble(SXL_TEXT_CSS);
  result = sxl_layout(css, 100, 300, INFINITY, SXL_LTR);
  frames = frame_is(css, 101, 0, 0, 240, 87) && frame_is(css, 103, 12, 6, 216, 20) && frame_is(css, 104, 0, 32, 240, 54) && frame_is(css, 105, 12, 7, 216, 40);
  check(result == SXL_OK && frames, "CSS mode: the bubble of record I1 at its maximum width, the wrapped text as wide as its box");
  result = sxl_layout(fit, 100, 300, INFINITY, SXL_RTL);
  frames = frame_is(fit, 101, 124, 0, 176, 87) && frame_is(fit, 105, 12, 7, 152, 40);
  check(result == SXL_OK && frames, "right to left: frames mirrored in their parents");
  sxl_tree_free(fit);
  sxl_tree_free(css);
}

static void incremental(void) {
  SxlTree *tree = bubble(SXL_TEXT_FIT);
  sxl_layout(tree, 100, 300, INFINITY, SXL_LTR);
  g_calls = 0;
  SxlResult result = sxl_layout(tree, 100, 300, INFINITY, SXL_LTR);
  SxlNode changed[16];
  int count = sxl_changed(tree, changed, 16);
  check(result == SXL_OK && g_calls == 0 && count == 0, "an unchanged tree: %d measure calls, %d changed frames", g_calls, count);
  SxlFrame before[7];
  for (int k = 0; k < 7; k++) sxl_frame(tree, 100 + (SxlNode)k, &before[k]);
  set_text(5, "10.8.12.30", 0, false);
  sxl_text_changed(tree, 105);
  g_calls = 0;
  result = sxl_layout(tree, 100, 300, INFINITY, SXL_LTR);
  count = sxl_changed(tree, changed, 16);
  bool listed = true;
  for (int k = 0; k < 7; k++) {
    SxlFrame after;
    sxl_frame(tree, 100 + (SxlNode)k, &after);
    bool differs = memcmp(&before[k], &after, sizeof after) != 0, found = false;
    for (int j = 0; j < count && j < 16; j++) found = found || changed[j] == 100 + (SxlNode)k;
    listed = listed && differs == found;
  }
  check(result == SXL_OK && g_calls == 1 && listed && frame_is(tree, 105, 12, 7, 216, 60), "one changed text: %d measure call; the %d nodes whose frames changed listed", g_calls, count);
  float width, scale;
  SxlWidthMode mode;
  result = sxl_text_call(tree, 105, &width, &mode, &scale);
  check(result == SXL_OK && width == 216 && mode == SXL_AT_MOST && scale == 1, "the measure call of a text's frame: %g, mode %d, scale %g", width, mode, scale);
  sxl_tree_free(tree);
}

static void flexed_sibling(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  set_text(1, "12.12.12.11", 0, false);
  set_text(2, "12.12", 0, false);
  sxl_box(tree, 1);
  sxl_box(tree, 2);
  sxl_text(tree, 3, 1);
  sxl_text(tree, 4, 2);
  sxl_style_value(tree, 1, SXL_S_WIDTH, SXL_EDGE_ALL, points(300));
  sxl_style_enum(tree, 2, SXL_S_FLEX_DIRECTION, SXL_FLEX_ROW);
  sxl_style_enum(tree, 2, SXL_S_JUSTIFY, SXL_JUSTIFY_SPACE_BETWEEN);
  sxl_style_enum(tree, 2, SXL_S_ALIGN_ITEMS, SXL_ALIGN_CENTER);
  sxl_style_float(tree, 3, SXL_S_SHRINK, 1);
  sxl_style_float(tree, 4, SXL_S_SHRINK, 1);
  sxl_set_children(tree, 1, (SxlNode[]){2}, 1);
  sxl_set_children(tree, 2, (SxlNode[]){3, 4}, 2);
  SxlResult first = sxl_layout(tree, 1, 300, INFINITY, SXL_LTR);
  bool shrunk = frame_is(tree, 3, 0, 0, 200, 40) && frame_is(tree, 4, 200, 0, 100, 40);
  sxl_text_changed(tree, 4);
  SxlResult again = sxl_layout(tree, 1, 300, INFINITY, SXL_LTR);
  bool kept = frame_is(tree, 3, 0, 0, 200, 40) && frame_is(tree, 4, 200, 0, 100, 40);
  check(first == SXL_OK && again == SXL_OK && shrunk && kept, "two shrinking texts by CSS's flex base sizes, record IRa; the unchanged one keeps its size when the other one changes");
  sxl_tree_free(tree);
}

static void trail(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  set_text(1, "6.6.6.6.6", 0, false);
  set_text(2, "5", 1, false);
  sxl_box(tree, 1);
  sxl_box(tree, 2);
  sxl_text(tree, 3, 1);
  sxl_text(tree, 4, 2);
  sxl_style_value(tree, 1, SXL_S_WIDTH, SXL_EDGE_ALL, points(300));
  sxl_style_enum(tree, 1, SXL_S_ALIGN_ITEMS, SXL_ALIGN_START);
  sxl_style_value(tree, 2, SXL_S_MAX_WIDTH, SXL_EDGE_ALL, points(240));
  sxl_style_value(tree, 2, SXL_S_PADDING, SXL_EDGE_VERTICAL, points(7));
  sxl_style_value(tree, 2, SXL_S_PADDING, SXL_EDGE_HORIZONTAL, points(12));
  sxl_style_enum(tree, 3, SXL_S_TEXT_WIDTH, SXL_TEXT_FIT);
  sxl_style_enum(tree, 4, SXL_S_POSITION_TYPE, SXL_POSITION_ABSOLUTE);
  sxl_style_value(tree, 4, SXL_S_MARGIN, SXL_EDGE_START, points(8));
  SxlNode root[] = {2}, bubble[] = {3, 4};
  sxl_set_children(tree, 1, root, 1);
  sxl_set_children(tree, 2, bubble, 2);
  sxl_trail(tree, 3, 4, SXL_TRAIL_BELOW_IF_DIRECTIONS_DIFFER);
  SxlResult result = sxl_layout(tree, 1, 300, INFINITY, SXL_LTR);
  bool frames = frame_is(tree, 2, 0, 0, 240, 54) && frame_is(tree, 3, 12, 7, 216, 40) && frame_is(tree, 4, 68, 27, 40, 20);
  check(result == SXL_OK && frames, "the trailer after the last line, record I7a");
  sxl_tree_free(tree);
}

static void references(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  set_text(1, "8.8.8.8", 3, false);
  sxl_box(tree, 1);
  sxl_box(tree, 2);
  sxl_box(tree, 3);
  sxl_text(tree, 4, 1);
  sxl_box(tree, 5);
  sxl_style_value(tree, 1, SXL_S_WIDTH, SXL_EDGE_ALL, points(300));
  sxl_style_enum(tree, 1, SXL_S_ALIGN_ITEMS, SXL_ALIGN_START);
  sxl_style_value(tree, 3, SXL_S_PADDING, SXL_EDGE_ALL, points(10));
  sxl_style_enum(tree, 4, SXL_S_TEXT_WIDTH, SXL_TEXT_FIT);
  sxl_style_value(tree, 5, SXL_S_WIDTH, SXL_EDGE_ALL, points(200));
  sxl_style_value(tree, 5, SXL_S_HEIGHT, SXL_EDGE_ALL, points(100));
  SxlNode root[] = {2}, column[] = {3, 5}, quote[] = {4};
  sxl_set_children(tree, 1, root, 1);
  sxl_set_children(tree, 2, column, 2);
  sxl_set_children(tree, 3, quote, 1);
  SxlResult ref = sxl_ref(tree, 3, SXL_MAX_WIDTH, 5, SXL_WIDTH, 1, 0);
  SxlResult result = sxl_layout(tree, 1, 300, INFINITY, SXL_LTR);
  bool frames = frame_is(tree, 2, 0, 0, 200, 160) && frame_is(tree, 3, 0, 0, 200, 60) && frame_is(tree, 4, 10, 10, 180, 40) && frame_is(tree, 5, 0, 60, 200, 100);
  check(ref == SXL_OK && result == SXL_OK && frames, "a maximum width referenced to the image's width, record K2");
  ref = sxl_ref(tree, 3, SXL_MAX_WIDTH, 5, SXL_WIDTH, 0.5f, 0);
  result = sxl_layout(tree, 1, 300, INFINITY, SXL_LTR);
  frames = frame_is(tree, 3, 0, 0, 100, 80) && frame_is(tree, 4, 10, 10, 80, 60);
  check(ref == SXL_OK && result == SXL_OK && frames, "a second reference to the same property replaces the first");
  check(sxl_ref(tree, 5, SXL_WIDTH, 3, SXL_WIDTH, 1, 0) == SXL_CYCLE, "a reference that closes a cycle refused");
  sxl_remove(tree, 5);
  check(sxl_layout(tree, 1, 300, INFINITY, SXL_LTR) == SXL_BAD_REF, "a reference to a removed node refused at layout");
  sxl_remove(tree, 3);
  check(sxl_layout(tree, 1, 300, INFINITY, SXL_LTR) == SXL_OK, "the tree laid out after the target is removed");
  sxl_tree_free(tree);
}

static void errors(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  set_text(1, "5", 0, false);
  check(sxl_tree_new(NULL, NULL, 1) == NULL && sxl_tree_new(measure, NULL, 0) == NULL, "a tree without a measurer or with a zero point scale refused");
  check(sxl_box(NULL, 1) == SXL_BAD_ARG, "no tree: SXL_BAD_ARG");
  check(sxl_box(tree, 1) == SXL_OK && sxl_box(tree, 1) == SXL_BAD_ARG, "an id in use: SXL_BAD_ARG");
  check(sxl_text(tree, 2, 1) == SXL_OK && sxl_set_children(tree, 2, (SxlNode[]){1}, 1) == SXL_BAD_ARG, "children of a text: SXL_BAD_ARG");
  check(sxl_style_enum(tree, 9, SXL_S_WRAP, SXL_WRAP) == SXL_NO_NODE, "an unknown node: SXL_NO_NODE");
  check(sxl_style_enum(tree, 1, SXL_S_JUSTIFY, 99) == SXL_BAD_ARG && sxl_style_enum(tree, 1, (SxlEnumStyle)99, 0) == SXL_BAD_ARG, "an enumeration value out of range: SXL_BAD_ARG");
  check(sxl_style_enum(tree, 1, SXL_S_TEXT_WIDTH, SXL_TEXT_FIT) == SXL_BAD_ARG && sxl_style_enum(tree, 2, SXL_S_TEXT_WIDTH, SXL_TEXT_FIT) == SXL_OK, "a text width mode of a box: SXL_BAD_ARG");
  check(sxl_style_float(tree, 1, SXL_S_GROW, NAN) == SXL_BAD_ARG && sxl_style_float(tree, 1, SXL_S_GROW, -1) == SXL_BAD_ARG, "a grow factor that is not a number or negative: SXL_BAD_ARG");
  SxlValue percent = {SXL_PERCENT, 10};
  check(sxl_style_value(tree, 1, SXL_S_MARGIN, SXL_EDGE_ALL, percent) == SXL_BAD_ARG && sxl_style_value(tree, 1, SXL_S_WIDTH, SXL_EDGE_TOP, points(1)) == SXL_BAD_ARG, "a percentage margin or a width with an edge: SXL_BAD_ARG");
  check(sxl_box(tree, 3) == SXL_OK && sxl_set_children(tree, 1, (SxlNode[]){3}, 1) == SXL_OK && sxl_set_children(tree, 3, (SxlNode[]){1}, 1) == SXL_CYCLE, "a child that contains its parent: SXL_CYCLE");
  check(sxl_set_children(tree, 1, (SxlNode[]){3, 3}, 2) == SXL_BAD_ARG, "a child listed twice: SXL_BAD_ARG");
  check(sxl_layout(tree, 3, 100, 100, SXL_LTR) == SXL_BAD_ARG && sxl_layout(tree, 1, -1, 100, SXL_LTR) == SXL_BAD_ARG, "a root with a parent or a negative width: SXL_BAD_ARG");
  check(sxl_trail(tree, 1, 3, SXL_TRAIL_BELOW_IF_RTL) == SXL_BAD_ARG && sxl_trail(tree, 2, 3, SXL_TRAIL_BELOW_IF_RTL) == SXL_OK && sxl_layout(tree, 1, 100, 100, SXL_LTR) == SXL_BAD_REF, "a trail of a box refused; a trailer that is not an absolutely positioned sibling refused at layout");
  check(sxl_remove(tree, 2) == SXL_OK && sxl_layout(tree, 1, 100, 100, SXL_LTR) == SXL_OK, "the tree laid out after that text is removed");
  check(sxl_ref(tree, 3, SXL_WIDTH, 1, SXL_MIN_WIDTH, 1, 0) == SXL_BAD_ARG && sxl_ref(tree, 3, SXL_WIDTH, 1, SXL_WIDTH, INFINITY, 0) == SXL_BAD_ARG, "a size reference to a minimum, or an infinite factor: SXL_BAD_ARG");
  check(sxl_ref(tree, 3, SXL_WIDTH, 1, SXL_WIDTH, 1, 0) == SXL_OK && sxl_layout(tree, 1, 100, 100, SXL_LTR) == SXL_BAD_REF, "a reference to the target's parent refused at layout");
  check(sxl_remove(tree, 3) == SXL_OK && sxl_layout(tree, 1, 100, 100, SXL_LTR) == SXL_OK, "the tree laid out after the reference's target is removed");
  sxl_tree_free(tree);
}

static void ids(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 1);
  SxlNode many[200];
  bool made = sxl_box(tree, 0xfffffff0u) == SXL_OK;
  for (int k = 0; k < 200; k++) {
    many[k] = 0x10000u * (SxlNode)k + 7;
    made = made && sxl_box(tree, many[k]) == SXL_OK && sxl_style_value(tree, many[k], SXL_S_HEIGHT, SXL_EDGE_ALL, points(10)) == SXL_OK;
  }
  made = made && sxl_set_children(tree, 0xfffffff0u, many, 200) == SXL_OK && sxl_layout(tree, 0xfffffff0u, 100, INFINITY, SXL_LTR) == SXL_OK;
  bool removed = true;
  for (int k = 0; k < 200; k += 2) removed = removed && sxl_remove(tree, many[k]) == SXL_OK;
  for (int k = 0; k < 200; k += 2) removed = removed && sxl_style_value(tree, many[k], SXL_S_HEIGHT, SXL_EDGE_ALL, points(10)) == SXL_NO_NODE;
  for (int k = 0; k < 200; k += 2) removed = removed && sxl_box(tree, many[k]) == SXL_OK;
  bool laid = sxl_layout(tree, 0xfffffff0u, 100, INFINITY, SXL_LTR) == SXL_OK && frame_is(tree, 0xfffffff0u, 0, 0, 100, 1000) && frame_is(tree, many[199], 0, 990, 100, 10);
  check(made && removed && laid, "caller ids anywhere in 32 bits, removed and given again");
  sxl_tree_free(tree);
}

static void point_scale(void) {
  SxlTree *tree = sxl_tree_new(measure, NULL, 2);
  sxl_box(tree, 1);
  sxl_box(tree, 2);
  sxl_style_value(tree, 2, SXL_S_WIDTH, SXL_EDGE_ALL, points(10.3f));
  sxl_style_value(tree, 2, SXL_S_HEIGHT, SXL_EDGE_ALL, points(10.2f));
  sxl_style_value(tree, 2, SXL_S_MARGIN, SXL_EDGE_START, points(0.3f));
  sxl_style_enum(tree, 1, SXL_S_ALIGN_ITEMS, SXL_ALIGN_START);
  sxl_set_children(tree, 1, (SxlNode[]){2}, 1);
  SxlResult result = sxl_layout(tree, 1, 100, 100, SXL_LTR);
  check(result == SXL_OK && frame_is(tree, 2, 0.5f, 0, 10, 10), "frames rounded to the pixels of point scale 2");
  sxl_tree_free(tree);
}

int main(void) {
  text_widths();
  incremental();
  flexed_sibling();
  trail();
  references();
  errors();
  ids();
  point_scale();
  printf("%s: %d failed\n", g_failures == 0 ? "PASS" : "FAIL", g_failures);
  return g_failures == 0 ? 0 : 1;
}
