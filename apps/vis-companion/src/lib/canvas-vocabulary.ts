/**
 * The closed vocabulary of a live `canvas`, read from `view.json`: the list of each
 * word, its default and its reader.
 */

import viewSchema from '../../../../contract/schema/view.json';
import type {
  ViewCanvasAnimation,
  ViewCanvasColor,
  ViewCanvasEdgeAnimation,
  ViewCanvasFill,
  ViewCanvasFlow,
  ViewCanvasKind,
  ViewCanvasLine,
  ViewCanvasMark,
  ViewCanvasMedia,
  ViewCanvasPattern,
  ViewCanvasPicture,
  ViewCanvasRoute,
  ViewCanvasShape,
  ViewCanvasSize,
} from './wire.generated';

const DEFS = viewSchema.$defs;

function words<T extends string>(def: { enum: string[] }): readonly T[] {
  return def.enum as readonly string[] as readonly T[];
}

export const CANVAS_KINDS = words<ViewCanvasKind>(DEFS.canvas_kind);
export const CANVAS_SHAPES = words<ViewCanvasShape>(DEFS.canvas_shape);
export const CANVAS_COLORS = words<ViewCanvasColor>(DEFS.canvas_color);
export const CANVAS_FILLS = words<ViewCanvasFill>(DEFS.canvas_fill);
export const CANVAS_LINES = words<ViewCanvasLine>(DEFS.canvas_line);
export const CANVAS_SIZES = words<ViewCanvasSize>(DEFS.canvas_size);
export const CANVAS_ANIMATIONS = words<ViewCanvasAnimation>(DEFS.canvas_animation);
export const CANVAS_ROUTES = words<ViewCanvasRoute>(DEFS.canvas_route);
export const CANVAS_MARKS = words<ViewCanvasMark>(DEFS.canvas_mark);
export const CANVAS_EDGE_ANIMATIONS = words<ViewCanvasEdgeAnimation>(DEFS.canvas_edge_animation);
export const CANVAS_FLOWS = words<ViewCanvasFlow>(DEFS.canvas_flow);
export const CANVAS_PATTERNS = words<ViewCanvasPattern>(DEFS.canvas_pattern);
export const CANVAS_PICTURE_FITS = words<NonNullable<ViewCanvasPicture['fit']>>(DEFS.canvas_picture.properties.fit);
export const CANVAS_MEDIA_KINDS = words<ViewCanvasMedia['kind']>(DEFS.canvas_media.properties.kind);

/** A reader of one word: an absent or unknown word is the schema default. */
function word<T extends string>(all: readonly T[], fallback: string): (raw: unknown) => T {
  return (raw) => ((all as readonly unknown[]).includes(raw) ? (raw as T) : (fallback as T));
}

/** A reader of one word that has no default: an absent or unknown word is nothing. */
function optionalWord<T extends string>(all: readonly T[]): (raw: unknown) => T | undefined {
  return (raw) => ((all as readonly unknown[]).includes(raw) ? (raw as T) : undefined);
}

export const canvasKind = word(CANVAS_KINDS, DEFS.canvas_kind.default);
export const canvasShape = word(CANVAS_SHAPES, DEFS.canvas_shape.default);
export const canvasColor = optionalWord(CANVAS_COLORS);
export const canvasFill = word(CANVAS_FILLS, DEFS.canvas_fill.default);
export const canvasLine = word(CANVAS_LINES, DEFS.canvas_line.default);
export const canvasSize = word(CANVAS_SIZES, DEFS.canvas_size.default);
export const canvasAnimation = optionalWord(CANVAS_ANIMATIONS);
export const canvasRoute = word(CANVAS_ROUTES, DEFS.canvas_route.default);
export const canvasStartMark = word(
  CANVAS_MARKS,
  DEFS.canvas_edge.properties.start_mark.default,
);
export const canvasEndMark = word(CANVAS_MARKS, DEFS.canvas_edge.properties.end_mark.default);
export const canvasEdgeAnimation = word(
  CANVAS_EDGE_ANIMATIONS,
  DEFS.canvas_edge_animation.default,
);
export const canvasFlowSetting = optionalWord(CANVAS_FLOWS);
export const canvasPattern = optionalWord(CANVAS_PATTERNS);
export const canvasPictureFit = word(
  CANVAS_PICTURE_FITS,
  DEFS.canvas_picture.properties.fit.default,
);
export const canvasMediaKind = optionalWord(CANVAS_MEDIA_KINDS);

/** The flow and the pattern of a board that states none. */
export const CANVAS_DEFAULT_FLOW = DEFS.canvas_flow.default as ViewCanvasFlow;
export const CANVAS_DEFAULT_PATTERN = DEFS.canvas_pattern.default as ViewCanvasPattern;
