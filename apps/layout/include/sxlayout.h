#ifndef SXLAYOUT_H
#define SXLAYOUT_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#if defined(__GNUC__) && !defined(_WIN32)
#define SXL_API __attribute__((visibility("default")))
#else
#define SXL_API
#endif

typedef struct SxlTree SxlTree;
typedef uint32_t SxlNode;

typedef enum { SXL_POINTS, SXL_PERCENT, SXL_AUTO } SxlUnit;

typedef struct {
  SxlUnit unit;
  float value;
} SxlValue;

typedef enum { SXL_LTR, SXL_RTL } SxlDirection;

typedef enum {
  SXL_EDGE_TOP, SXL_EDGE_BOTTOM, SXL_EDGE_START, SXL_EDGE_END,
  SXL_EDGE_HORIZONTAL, SXL_EDGE_VERTICAL, SXL_EDGE_ALL
} SxlEdge;

typedef enum {
  SXL_S_FLEX_DIRECTION, SXL_S_WRAP, SXL_S_JUSTIFY, SXL_S_ALIGN_ITEMS,
  SXL_S_ALIGN_SELF, SXL_S_POSITION_TYPE, SXL_S_TEXT_WIDTH
} SxlEnumStyle;

typedef enum { SXL_FLEX_COLUMN, SXL_FLEX_ROW } SxlFlexDirection;

typedef enum { SXL_NO_WRAP, SXL_WRAP } SxlWrap;

typedef enum { SXL_JUSTIFY_START, SXL_JUSTIFY_CENTER, SXL_JUSTIFY_END, SXL_JUSTIFY_SPACE_BETWEEN } SxlJustify;

typedef enum { SXL_ALIGN_AUTO, SXL_ALIGN_STRETCH, SXL_ALIGN_START, SXL_ALIGN_CENTER, SXL_ALIGN_END } SxlAlign;

typedef enum { SXL_POSITION_RELATIVE, SXL_POSITION_ABSOLUTE } SxlPositionType;

typedef enum { SXL_TEXT_CSS, SXL_TEXT_FIT } SxlTextWidth;

typedef enum { SXL_S_GROW, SXL_S_SHRINK, SXL_S_ASPECT_RATIO } SxlFloatStyle;

typedef enum {
  SXL_S_BASIS, SXL_S_WIDTH, SXL_S_HEIGHT, SXL_S_MIN_WIDTH, SXL_S_MIN_HEIGHT,
  SXL_S_MAX_WIDTH, SXL_S_MAX_HEIGHT, SXL_S_GAP, SXL_S_MARGIN, SXL_S_PADDING, SXL_S_INSET
} SxlValueStyle;

typedef enum { SXL_EXACTLY, SXL_AT_MOST, SXL_UNBOUNDED } SxlWidthMode;

typedef enum { SXL_TRAIL_BELOW_IF_DIRECTIONS_DIFFER, SXL_TRAIL_BELOW_IF_RTL } SxlTrailRule;

typedef struct {
  float width;
  float height;
  float firstBaseline;
  float lastBaseline;
  float lastLineEnd;
  float longestLine;
  int32_t lineCount;
  SxlDirection direction;
} SxlTextMetrics;

typedef SxlTextMetrics (*SxlMeasure)(void *ctx, int64_t textId, float maxWidth, SxlWidthMode widthMode, float scale, SxlDirection direction);

typedef enum {
  SXL_WIDTH, SXL_HEIGHT, SXL_MIN_WIDTH, SXL_MAX_WIDTH, SXL_MIN_HEIGHT, SXL_MAX_HEIGHT,
  SXL_START, SXL_END, SXL_TOP, SXL_BOTTOM, SXL_CENTER_X, SXL_CENTER_Y, SXL_LAST_BASELINE
} SxlProp;

typedef struct {
  float x;
  float y;
  float width;
  float height;
  float firstBaseline;
  float lastBaseline;
} SxlFrame;

typedef enum { SXL_OK, SXL_CYCLE, SXL_NO_NODE, SXL_BAD_REF, SXL_BAD_TREE, SXL_BAD_ARG } SxlResult;

SXL_API SxlTree *sxl_tree_new(SxlMeasure measure, void *ctx, float pointScale);
SXL_API void sxl_tree_free(SxlTree *tree);

SXL_API SxlResult sxl_box(SxlTree *tree, SxlNode node);
SXL_API SxlResult sxl_text(SxlTree *tree, SxlNode node, int64_t textId);
SXL_API SxlResult sxl_style_enum(SxlTree *tree, SxlNode node, SxlEnumStyle style, int32_t value);
SXL_API SxlResult sxl_style_float(SxlTree *tree, SxlNode node, SxlFloatStyle style, float value);
SXL_API SxlResult sxl_style_value(SxlTree *tree, SxlNode node, SxlValueStyle style, SxlEdge edge, SxlValue value);
SXL_API SxlResult sxl_set_children(SxlTree *tree, SxlNode parent, const SxlNode *children, int32_t count);
SXL_API SxlResult sxl_text_changed(SxlTree *tree, SxlNode text);
SXL_API SxlResult sxl_trail(SxlTree *tree, SxlNode text, SxlNode trailer, SxlTrailRule rule);
SXL_API SxlResult sxl_ref(SxlTree *tree, SxlNode target, SxlProp prop, SxlNode source, SxlProp sourceProp, float factor, float offset);
SXL_API SxlResult sxl_remove(SxlTree *tree, SxlNode node);

SXL_API SxlResult sxl_layout(SxlTree *tree, SxlNode root, float width, float height, SxlDirection direction);
SXL_API SxlResult sxl_frame(const SxlTree *tree, SxlNode node, SxlFrame *frame);
SXL_API SxlResult sxl_text_call(const SxlTree *tree, SxlNode text, float *maxWidth, SxlWidthMode *widthMode, float *scale);
SXL_API int32_t sxl_changed(const SxlTree *tree, SxlNode *out, int32_t capacity);

#ifdef __cplusplus
}
#endif

#endif
