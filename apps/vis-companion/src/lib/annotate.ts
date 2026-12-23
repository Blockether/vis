import { canvasPngBlob } from './image-file';
import { partPixels, type Point, type Rect } from './zoom-pan';

/**
 * Drawing ON something, as a model: what a stroke is, what colour it can be,
 * and how strokes are painted and flattened into the picture they annotate.
 *
 * This is the half of annotation that has nothing to do with a picture viewer,
 * which is why it is not inside one. A PDF page, an HTML artifact and a plain
 * attachment all annotate through exactly these functions, and a test can put a
 * stroke through them without a browser, a pointer or a screen.
 */

/**
 * What the editor's hand is doing. Select moves the picture; the rest make,
 * write or remove marks.
 */
export type Tool = 'select' | 'pen' | 'text' | 'shape' | 'ellipse' | 'triangle' | 'eraser';

/**
 * One mark on the sheet. A pen mark is its points; a shape is its two corners;
 * text sits at its one point. All in the picture's own pixels.
 */
export type Stroke = {
  color: string;
  width: number;
  points: Point[];
  kind?: 'pen' | 'shape' | 'text';
  text?: string;
  figure?: 'ellipse' | 'triangle';
};

/** The ink row of the editor, left to right: five inks, the rest via the custom swatch. White is the default. */
export const PEN_COLORS = [
  { value: '#ffffff', label: 'White' },
  { value: '#dc2626', label: 'Red' },
  { value: '#e9a31f', label: 'Yellow' },
  { value: '#4c9a46', label: 'Green' },
  { value: '#3b5ff0', label: 'Blue' },
] as const;

// Pick the greater of the black and white contrast ratios in linear sRGB.
export function contrastingText(background: string | null): string {
  if (!background) return PEN_COLORS[0].value;
  const [r, g, b] = [1, 3, 5].map(start => {
    const channel = parseInt(background.slice(start, start + 2), 16) / 255;
    return channel <= 0.04045 ? channel / 12.92 : ((channel + 0.055) / 1.055) ** 2.4;
  });
  const luminance = 0.2126 * r + 0.7152 * g + 0.0722 * b;
  return (luminance + 0.05) / 0.05 >= 1.05 / (luminance + 0.05) ? '#000000' : PEN_COLORS[0].value;
}

/**
 * How wide the nib is on THIS picture. A stroke is a fraction of the picture's
 * own pixels, so the same gesture reads the same on a phone screenshot and on a
 * rendered A4 page, and never lands as a hairline on the big one. `scale` is
 * the editor's width slider.
 */
export function strokeWidthFor(width: number, height: number, scale = 1): number {
  return Math.max(3, Math.max(width, height) * 0.006) * scale;
}

export const TEXT_SIZE_PER_WIDTH = 6;
export function textSizeFor(stroke: Pick<Stroke, 'width'>): number {
  return Math.max(12, stroke.width * TEXT_SIZE_PER_WIDTH);
}

export const ANNOTATION_LINE_HEIGHT = 1.2;

/** The canvas font for a text mark of `size` pixels. */
export function textFont(size: number): string {
  const style = getComputedStyle(document.documentElement);
  return `${style.getPropertyValue('--annotation-weight').trim()} ${size}px ${style.getPropertyValue('--annotation-family').trim()}`;
}

/**
 * Where a pointer landed in the picture's OWN pixels. The canvas is displayed
 * at whatever size the layout gave it, so a stroke has to be recorded in the
 * grid it will be flattened into, or an edit drifts when the window changes.
 */
export function canvasPoint(
  canvas: HTMLCanvasElement,
  clientX: number,
  clientY: number,
): Point | null {
  const rect = canvas.getBoundingClientRect();
  if (!rect.width || !rect.height) return null;
  return {
    x: ((clientX - rect.left) / rect.width) * canvas.width,
    y: ((clientY - rect.top) / rect.height) * canvas.height,
  };
}

function nib(context: CanvasRenderingContext2D, stroke: Stroke): void {
  context.strokeStyle = stroke.color;
  context.fillStyle = stroke.color;
  context.lineWidth = stroke.width;
  context.lineCap = 'round';
  context.lineJoin = 'round';
}

function middle(a: Point, b: Point): Point {
  return { x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 };
}

/**
 * One mark. A single pen tap is a DOT — a polyline of one point paints
 * nothing. A pen line runs through the midpoints of its samples, so a fast
 * hand draws a curve and not a chain of corners.
 */
export function paintStroke(context: CanvasRenderingContext2D, stroke: Stroke): void {
  const first = stroke.points[0];
  if (!first) return;
  nib(context, stroke);
  if (stroke.kind === 'text') {
    const size = textSizeFor(stroke);
    context.font = textFont(size);
    context.textBaseline = 'top';
    (stroke.text ?? '').split('\n').forEach((line, index) => {
      context.fillText(line, first.x, first.y + index * size * ANNOTATION_LINE_HEIGHT);
    });
    return;
  }
  if (stroke.kind === 'shape') {
    const corner = stroke.points[1] ?? first;
    if (stroke.figure) {
      const cx = (first.x + corner.x) / 2;
      context.beginPath();
      if (stroke.figure === 'ellipse') {
        context.ellipse(cx, (first.y + corner.y) / 2, Math.abs(first.x - cx), Math.abs(first.y - corner.y) / 2, 0, 0, Math.PI * 2);
      } else {
        context.moveTo(cx, first.y);
        context.lineTo(corner.x, corner.y);
        context.lineTo(first.x, corner.y);
        context.closePath();
      }
      context.stroke();
      return;
    }
    context.strokeRect(first.x, first.y, corner.x - first.x, corner.y - first.y);
    return;
  }
  if (stroke.points.length === 1) {
    context.beginPath();
    context.arc(first.x, first.y, stroke.width / 2, 0, Math.PI * 2);
    context.fill();
    return;
  }
  const points = stroke.points;
  context.beginPath();
  context.moveTo(first.x, first.y);
  for (let index = 1; index < points.length - 1; index += 1) {
    const through = middle(points[index], points[index + 1]);
    context.quadraticCurveTo(points[index].x, points[index].y, through.x, through.y);
  }
  const last = points[points.length - 1];
  context.lineTo(last.x, last.y);
  context.stroke();
}

/** Every mark from an empty layer: undo and clear are exactly this. */
export function repaintStrokes(
  context: CanvasRenderingContext2D,
  canvas: HTMLCanvasElement,
  strokes: readonly Stroke[],
): void {
  context.clearRect(0, 0, canvas.width, canvas.height);
  for (const stroke of strokes) paintStroke(context, stroke);
}

/**
 * Just the piece of a pen line the hand moved through. Repainting the whole
 * layer on every pointer move is what makes a pen feel like it is dragging
 * behind the finger. The piece ends at the newest midpoint; the stroke's own
 * repaint on lift adds the last half-sample.
 */
export function paintTail(context: CanvasRenderingContext2D, stroke: Stroke): void {
  const points = stroke.points;
  const count = points.length;
  if (count < 2) return;
  nib(context, stroke);
  context.beginPath();
  if (count === 2) {
    context.moveTo(points[0].x, points[0].y);
    context.lineTo(points[1].x, points[1].y);
  } else {
    const from = count === 3 ? points[0] : middle(points[count - 3], points[count - 2]);
    const to = middle(points[count - 2], points[count - 1]);
    context.moveTo(from.x, from.y);
    context.quadraticCurveTo(points[count - 2].x, points[count - 2].y, to.x, to.y);
  }
  context.stroke();
}

function segmentDistance(point: Point, a: Point, b: Point): number {
  const dx = b.x - a.x;
  const dy = b.y - a.y;
  const length = dx * dx + dy * dy;
  const t = length ? Math.min(1, Math.max(0, ((point.x - a.x) * dx + (point.y - a.y) * dy) / length)) : 0;
  return Math.hypot(point.x - (a.x + t * dx), point.y - (a.y + t * dy));
}

/** Whether an eraser of `radius` at `point` touches this mark. */
export function touchesStroke(stroke: Stroke, point: Point, radius: number): boolean {
  const first = stroke.points[0];
  if (!first) return false;
  const reach = radius + stroke.width / 2;
  if (stroke.kind === 'text') {
    const size = textSizeFor(stroke);
    const lines = (stroke.text ?? '').split('\n');
    const wide = Math.max(...lines.map((line) => line.length)) * size * 0.6;
    const tall = lines.length * size * ANNOTATION_LINE_HEIGHT;
    return (
      point.x >= first.x - radius &&
      point.x <= first.x + wide + radius &&
      point.y >= first.y - radius &&
      point.y <= first.y + tall + radius
    );
  }
  if (stroke.kind === 'shape') {
    const corner = stroke.points[1] ?? first;
    const a = first;
    const b = { x: corner.x, y: first.y };
    const c = corner;
    const d = { x: first.x, y: corner.y };
    const cx = (a.x + c.x) / 2;
    if (stroke.figure === 'triangle') {
      const tip = { x: cx, y: a.y };
      return [[tip, c], [c, d], [d, tip]].some(([from, to]) => segmentDistance(point, from, to) <= reach);
    }
    if (stroke.figure === 'ellipse') {
      const cy = (a.y + c.y) / 2;
      const rx = Math.abs(cx - a.x);
      const ry = Math.abs(cy - a.y);
      const x = point.x - cx;
      const y = point.y - cy;
      const inside = (w: number, h: number) => w > 0 && h > 0 && (x / w) ** 2 + (y / h) ** 2 <= 1;
      return inside(rx + reach, ry + reach) && !inside(rx - reach, ry - reach);
    }
    return [
      [a, b],
      [b, c],
      [c, d],
      [d, a],
    ].some(([from, to]) => segmentDistance(point, from, to) <= reach);
  }
  if (stroke.points.length === 1) return Math.hypot(point.x - first.x, point.y - first.y) <= reach;
  return stroke.points
    .slice(1)
    .some((to, index) => segmentDistance(point, stroke.points[index], to) <= reach);
}

/**
 * The picture with its annotations burned in, at the picture's own resolution.
 * The original bytes are never touched: this is a NEW image, which is what lets
 * a drawn-on document page travel to the model while the document stays put.
 *
 * Given a `part` — a rectangle in fractions of the picture, from
 * {@link visiblePart} — only that rectangle is written, at the resolution it
 * has in the ORIGINAL: trimming to what is on screen keeps every pixel of the
 * region it keeps, instead of re-encoding the screen's own view of it.
 */
export function flattenAnnotations(
  picture: HTMLImageElement,
  annotations: HTMLCanvasElement | null,
  part: Rect | null = null,
  { turns = 0, flipped = false }: { turns?: number; flipped?: boolean } = {},
): Promise<Blob> {
  const width = picture.naturalWidth;
  const height = picture.naturalHeight;
  if (!width || !height) throw new Error('Image is not ready');
  const crop = part ?? { x: 0, y: 0, width: 1, height: 1 };
  const source = {
    x: crop.x * width,
    y: crop.y * height,
    ...partPixels(crop, width, height),
  };
  const output = document.createElement('canvas');
  output.width = turns % 2 ? source.height : source.width;
  output.height = turns % 2 ? source.width : source.height;
  const context = output.getContext('2d');
  if (!context) throw new Error('Image editing is unavailable');
  if (turns || flipped) {
    context.translate(output.width / 2, output.height / 2);
    context.scale(flipped ? -1 : 1, 1);
    context.rotate(-turns * Math.PI / 2);
    context.translate(-source.width / 2, -source.height / 2);
  }
  context.drawImage(
    picture,
    source.x,
    source.y,
    source.width,
    source.height,
    0,
    0,
    source.width,
    source.height,
  );
  if (annotations?.width && annotations.height) {
    // The layer is fitted to the picture's own pixels, so the SAME rectangle
    // cuts the strokes: a trim keeps the marks that were inside it.
    context.drawImage(
      annotations,
      crop.x * annotations.width,
      crop.y * annotations.height,
      crop.width * annotations.width,
      crop.height * annotations.height,
      0,
      0,
      source.width,
      source.height,
    );
  }
  return canvasPngBlob(output);
}
