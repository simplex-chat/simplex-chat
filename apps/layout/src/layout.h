#ifndef F1_LAYOUT_H
#define F1_LAYOUT_H

#include <stdbool.h>
#include <stdint.h>

enum { BC_X, BC_Y };
enum { BC_START, BC_TOP, BC_END, BC_BOTTOM };

#define BC_PARENT (-2)

typedef enum { BC_COLUMN, BC_ROW } bc_direction;
typedef enum { BC_FLOW, BC_GRID, BC_ALT, BC_SOLVE } bc_kind;
typedef enum { BC_STRETCH, BC_ALIGN_START, BC_ALIGN_CENTER, BC_ALIGN_END } bc_align;
typedef enum { BC_PACK_START, BC_PACK_CENTER, BC_PACK_END, BC_PACK_BETWEEN } bc_pack;
typedef enum { BC_EXACTLY, BC_AT_MOST, BC_UNBOUNDED } bc_mode;
typedef enum { BC_AUTO, BC_POINTS, BC_PERCENT, BC_FIT } bc_unit;
typedef enum { BC_TRACK_POINTS, BC_TRACK_MAX, BC_TRACK_FR } bc_track_kind;
typedef enum { BC_TRAIL_BELOW_IF_DIRECTIONS_DIFFER, BC_TRAIL_BELOW_IF_RTL } bc_trail_rule;
typedef enum { BC_ABOVE, BC_BELOW, BC_EITHER } bc_side;
typedef enum { BC_LT, BC_LE, BC_EQ, BC_GE, BC_GT } bc_op;
typedef enum { BC_COND_NONE, BC_COND_SIZE, BC_COND_ENV, BC_COND_MARK } bc_cond_kind;
typedef enum { BC_AVAILABLE_WIDTH, BC_AVAILABLE_HEIGHT, BC_CONSTANT } bc_operand;
typedef enum {
  BC_P_W, BC_P_H, BC_P_MINW, BC_P_MAXW, BC_P_MINH, BC_P_MAXH,
  BC_P_X, BC_P_Y, BC_P_R, BC_P_B, BC_P_CX, BC_P_CY, BC_P_BL
} bc_prop;
typedef enum { BC_V_L, BC_V_T, BC_V_R, BC_V_B, BC_V_W, BC_V_H, BC_V_CX, BC_V_CY, BC_V_FREE } bc_var;

typedef struct {
  bc_unit unit;
  float value, offset;
} bc_length;

typedef struct {
  bc_track_kind kind;
  float value;
} bc_track;

typedef struct {
  bc_cond_kind kind;
  bc_operand left, right;
  bc_op op;
  int subject;
  float factor, value;
  bool negate;
} bc_cond;

typedef struct {
  bc_kind kind;
  bc_direction direction;
  bc_length size[2], min[2], max[2], inset[4], basis;
  float margin[4], padding[4];
  float gap, ratio, ratio_max, grow, shrink;
  bc_align align;
  bc_pack pack;
  bool overlay, wrap, longest, mark;
  int row, column, ntracks;
  const bc_track *tracks;
  bc_cond when;
  int trail;
  float trail_gap, fit;
  bc_trail_rule trail_rule;
  int anchor, range_from, range_to;
  bc_align anchor_x;
  bc_side anchor_y;
  bool clamp;
} bc_style;

typedef struct {
  float x, y, width, height;
} bc_frame;

typedef struct {
  float width, height, first_baseline, last_baseline, last_line_end, longest_line;
  int lines;
  bool rtl;
} bc_metrics;

typedef struct {
  int node;
  bc_prop prop;
  float factor;
} bc_term;

typedef struct {
  int node;
  bc_var var;
  int free;
  double coef;
} bc_sterm;

typedef struct {
  uint64_t computed;
  double solver_us;
  int solves, refused;
} bc_stats;

typedef bc_metrics (*bc_measure)(void *text, float width, bc_mode mode, float scale);
typedef bc_frame (*bc_range)(void *text, float width, float scale, int from, int to);
typedef double (*bc_clock)(void);

typedef enum { BC_OK, BC_FAILED, BC_CYCLE, BC_BAD_REF } bc_result;

typedef struct bc_tree bc_tree;

bc_style bc_default_style(void);
bc_tree *bc_new(bc_measure measure, bc_range range, int capacity);
void bc_free(bc_tree *tree);
void bc_set_clock(bc_tree *tree, bc_clock clock);
void bc_set_env(bc_tree *tree, int index, float value);
void bc_set_point_scale(bc_tree *tree, float scale);
int bc_add(bc_tree *tree, int parent, const bc_style *style, void *text);
bc_result bc_ref(bc_tree *tree, int target, bc_prop prop, const bc_term *terms, int count, float offset);
int bc_relation(bc_tree *tree, int container, const bc_sterm *terms, int count, double constant, int op, double strength);
int bc_free_vars(bc_tree *tree, int container, int count);
void bc_trail(bc_tree *tree, int text, int trailer, bc_trail_rule rule);
bc_style bc_style_of(const bc_tree *tree, int node);
void bc_set_style(bc_tree *tree, int node, const bc_style *style);
void bc_set_children(bc_tree *tree, int parent, const int *children, int count);
void bc_remove(bc_tree *tree, int node);
int bc_parent(const bc_tree *tree, int node);
int bc_first(const bc_tree *tree, int node);
int bc_next(const bc_tree *tree, int node);
void bc_dirty(bc_tree *tree, int node);
bc_result bc_layout(bc_tree *tree, int root, float width, float height, bool rtl);
bc_frame bc_frame_of(const bc_tree *tree, int node);
bc_metrics bc_metrics_of(const bc_tree *tree, int node);
bool bc_hidden(const bc_tree *tree, int node);
float bc_scale_of(const bc_tree *tree, int node);
int bc_changed(const bc_tree *tree, const int **nodes);
bc_stats bc_stats_of(const bc_tree *tree);
void bc_reset_stats(bc_tree *tree);

#endif
