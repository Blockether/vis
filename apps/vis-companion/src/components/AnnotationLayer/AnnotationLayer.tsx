import { Input } from '@/components/Input/Input';
import {
  useEffect,
  useEffectEvent,
  useImperativeHandle,
  useRef,
  useState,
  type KeyboardEvent as ReactKeyboardEvent,
  type PointerEvent as ReactPointerEvent,
  type ReactNode,
  type Ref,
} from 'react';
import {
  canvasPoint,
  paintStroke,
  paintTail,
  repaintStrokes,
  strokeWidthFor,
  ANNOTATION_LINE_HEIGHT,
  textFont,
  textSizeFor,
  TEXT_SIZE_PER_WIDTH,
  touchesStroke,
  type Stroke,
  type Tool,
} from '@/lib/annotate';
import type { Point, Rect } from '@/lib/zoom-pan';
import {
  EraserToolIcon,
  CheckIcon,
  PenToolIcon,
  RedoIcon,
  SelectToolIcon,
  TextSizeIcon,
  TextToolIcon,
  UndoIcon,
} from '@/components/Icons/Icons';
import { DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { COMPACT_MENU } from '@/lib/ui/menu-sizes';
import { RangeSlider } from '@/components/RangeSlider/RangeSlider';
import { Button } from '@/components/Button/Button';

/**
 * A transparent sheet you can draw on, and the tools that drive it.
 *
 * The layer owns ONE thing: the marks on this picture. It does not know what
 * is underneath it, whether that picture is zoomed, where it came from, or
 * where the result is going — which is exactly why a PDF page, an HTML capture
 * and a plain attachment can all be annotated by mounting the same component
 * over them. Marks live in refs and are painted straight onto the canvas,
 * because a pen that re-renders React on every pointer move drags behind the
 * finger; React hears only how MANY marks exist and whether undo and redo can
 * act.
 *
 * History is a list of whole sheets, not of strokes: an eraser removes marks,
 * and undo must put them back as surely as it takes a stroke away.
 */

type Sheet = { width: number; height: number; strokes: Stroke[]; source: string | null };

export type MarkStyle = { color: string; size: number; fontSize?: number };

/** What an owner may ask of the layer it mounted. */
export interface AnnotationSurface {
  deselect(): void;
  editText(): void;
  deleteSelection(): void;
  styleSelection(change: Partial<MarkStyle>, continuing?: boolean): void;
  /** Match a picture's own pixel grid. Resizing a canvas erases it, so this clears. */
  fit(width: number, height: number): void;
  crop(x: number, y: number, width: number, height: number, source: string, flattened?: boolean): void;
  /** Step back one change. */
  undo(): void;
  redo(): void;
  /** Drop every mark. */
  clear(): void;
  /**
   * Abandon the gesture in progress. A second finger landed, so what looked like
   * a pen was the start of a pinch: the marks it left are not wanted.
   */
  cancelStroke(): void;
  /**
   * Draw from anywhere on screen, in client coordinates — the picture's own
   * margin included. A stroke that starts beside the sheet and crosses onto it
   * paints from the moment it arrives, instead of needing a first touch that
   * lands exactly inside the edge.
   */
  beginAt(clientX: number, clientY: number): boolean;
  extendTo(clientX: number, clientY: number): void;
  endStroke(): void;
  /** The painted sheet, to compose over the picture it annotates. */
  canvas(): HTMLCanvasElement | null;
}

/** A text mark being typed: where it sits, in picture pixels, and its look. */
interface Draft {
  original?: Stroke;
  at: Point;
  color: string;
  width: number;
  left: string;
  top: string;
  /** The font size on screen, in the layout pixels of the sheet. */
  screenSize: number;
  text: string;
}

type AnnotationProps = {
  ref?: Ref<AnnotationSurface>;
  /** Off, the sheet is inert and every pointer reaches the picture below it. */
  active: boolean;
  /** A CSS colour. */
  color: string;
  tool?: Tool;
  redraw?: boolean;
  zoom?: number;
  /** The width slider: 1 is the nib the picture's size gives. */
  size?: number;
  className?: string;
  label?: string;
  textColorAt?: (x: number, y: number) => string;
  onCropRestore?: (source: string | null) => void;
  onSelectionChange?: (style: MarkStyle | null) => void;
  /** How many marks exist now — an owner enables Apply with it. */
  onStrokesChange?: (count: number) => void;
  onUndoChange?: (available: boolean) => void;
  onRedoChange?: (available: boolean) => void;
};

function useAnnotationSurface({
  ref,
  active,
  color,
  tool = 'pen',
  redraw = false,
  size = 1,
  textColorAt,
  onCropRestore,
  onSelectionChange,
  onStrokesChange,
  onUndoChange,
  onRedoChange,
}: AnnotationProps) {
  const canvasRef = useRef<HTMLCanvasElement | null>(null);
  const source = useRef<string | null>(null);
  const strokesRef = useRef<Stroke[]>([]);
  const moving = useRef<{
    index: number; origin: Point; stroke: Stroke; changed: boolean; resize?: Resize;
  } | null>(null);
  const selection = useRef<Stroke | null>(null);
  const [selected, setSelected] = useState<{ stroke: Stroke; width: number; height: number } | null>(null);
  const past = useRef<Sheet[]>([]);
  const future = useRef<Sheet[]>([]);
  // The gesture in flight: a pen or shape mark, or an eraser pass.
  const drawingRef = useRef<{ stroke: Stroke; replacing: boolean } | null>(null);
  const erasingRef = useRef<{ erased: boolean } | null>(null);
  const [draft, setDraft] = useState<Draft | null>(null);
  const draftRef = useRef<Draft | null>(null);
  const callbacks = useRef({ textColorAt, onCropRestore, onSelectionChange, onStrokesChange, onUndoChange, onRedoChange });
  // Read by the imperative surface, which is built once: a pointer that arrives
  // from an owner must use the pen this render holds, not the first one.
  const pen = useRef({ active, color, tool, size, redraw });
  useEffect(() => {
    callbacks.current = { textColorAt, onCropRestore, onSelectionChange, onStrokesChange, onUndoChange, onRedoChange };
    pen.current = { active, color, tool, size, redraw };
  });

  function select(stroke: Stroke | null) {
    const previous = selection.current;
    selection.current = stroke;
    const canvas = canvasRef.current;
    if (previous !== stroke && (!previous || !stroke || previous.kind !== stroke.kind || previous.width !== stroke.width || previous.color !== stroke.color)) {
      callbacks.current.onSelectionChange?.(stroke && canvas
        ? {
            color: stroke.color,
            size: stroke.width / strokeWidthFor(canvas.width, canvas.height),
            fontSize: stroke.kind === 'text' ? Math.round(textSizeFor(stroke)) : undefined,
          }
        : null);
    }
    setSelected(stroke && canvas ? { stroke, width: canvas.width, height: canvas.height } : null);
  }

  function busy(): boolean {
    return moving.current !== null || drawingRef.current !== null || erasingRef.current !== null;
  }

  function announce(): void {
    const { onStrokesChange: count, onUndoChange: undo, onRedoChange: redo } = callbacks.current;
    undo?.(past.current.length > 0);
    redo?.(!busy() && future.current.length > 0);
    count?.(strokesRef.current.length);
  }

  function dropSelection(): void {
    const selection = window.getSelection?.();
    if (selection && selection.rangeCount > 0) selection.removeAllRanges();
  }

  function paint(): void {
    const canvas = canvasRef.current;
    const context = canvas?.getContext('2d');
    if (!canvas || !context) return;
    const current = draftRef.current;
    const strokes = strokesRef.current;
    if (!current) {
      repaintStrokes(context, canvas, strokes);
      return;
    }
    // Keep the glyphs on the same pixel grid and in the same layer while typing.
    const preview: Stroke = {
      kind: 'text', color: current.color, width: current.width, points: [current.at], text: current.text,
    };
    repaintStrokes(context, canvas, current.original
      ? strokes.map(stroke => stroke === current.original ? preview : stroke)
      : [...strokes, preview]);
  }

  function repaint(): void {
    paint();
    announce();
  }

  function snapshot(): Sheet {
    const canvas = canvasRef.current;
    return {
      width: canvas?.width ?? 0, height: canvas?.height ?? 0,
      strokes: strokesRef.current, source: source.current,
    };
  }

  function restore(sheet: Sheet, destination: Sheet[]) {
    const canvas = canvasRef.current;
    if (!canvas) return;
    destination.push(snapshot());
    if (source.current !== sheet.source) {
      source.current = sheet.source;
      canvas.width = sheet.width;
      canvas.height = sheet.height;
      callbacks.current.onCropRestore?.(sheet.source);
    }
    strokesRef.current = sheet.strokes;
    repaint();
  }

  /** Keep the sheet as it is now, so the next change can be undone. */
  function remember(): void {
    past.current.push(snapshot());
    strokesRef.current = [...strokesRef.current];
  }

  function commitDraft(): void {
    const current = draftRef.current;
    if (!current) return;
    draftRef.current = null;
    setDraft(null);
    const text = current.text.trim() ? current.text : '';
    const original = current.original;
    if (original) {
      const index = strokesRef.current.indexOf(original);
      if (!text || text === original.text || index < 0) {
        paint();
        return;
      }
      remember();
      future.current = [];
      strokesRef.current[index] = { ...original, text };
      repaint();
      return;
    }
    if (!text) return paint();
    remember();
    future.current = [];
    strokesRef.current.push({
      kind: 'text',
      color: current.color,
      width: current.width,
      points: [current.at],
      text,
    });
    repaint();
  }

  function openDraft(canvas: HTMLCanvasElement, point: Point, original?: Stroke): void {
    const at = original?.points[0] ?? {
      x: Math.min(Math.max(point.x, 0), canvas.width),
      y: Math.min(Math.max(point.y, 0), canvas.height),
    };
    const width = original?.width ?? strokeWidthFor(canvas.width, canvas.height, pen.current.size);
    const ratio = canvas.clientWidth && canvas.width ? canvas.clientWidth / canvas.width : 1;
    const next: Draft = {
      at,
      left: `${(at.x / canvas.width) * 100}%`,
      top: `${(at.y / canvas.height) * 100}%`,
      original,
      color: original?.color ?? callbacks.current.textColorAt?.(at.x / canvas.width, at.y / canvas.height) ?? pen.current.color,
      width,
      screenSize: textSizeFor({ width }) * ratio,
      text: original?.text ?? '',
    };
    draftRef.current = next;
    if (original) paint();
    setDraft(next);
  }

  function erase(point: Point, canvas: HTMLCanvasElement): void {
    const pass = erasingRef.current;
    if (!pass) return;
    const radius = strokeWidthFor(canvas.width, canvas.height, pen.current.size) * 1.5;
    const kept = strokesRef.current.filter((stroke) => !touchesStroke(stroke, point, radius));
    if (kept.length === strokesRef.current.length) return;
    strokesRef.current = kept;
    pass.erased = true;
    repaint();
  }

  /**
   * The three moves of a hand, in client coordinates and nothing else, so the
   * sheet's own pointer handlers and an owner forwarding a gesture that started
   * off the sheet run the SAME code. Each answers whether it did anything.
   */
  function startStroke(clientX: number, clientY: number): boolean {
    const canvas = canvasRef.current;
    const { active: on, tool: hand, color: ink, size: scale } = pen.current;
    if (!on || busy() || !canvas) return false;
    const point = canvasPoint(canvas, clientX, clientY);
    if (!point) return false;
    commitDraft();
    const original = pen.current.redraw && selection.current;
    if (original && original.kind !== 'text') {
      const index = strokesRef.current.indexOf(original);
      if (index < 0) return false;
      remember();
      const stroke = { ...original, points: original.kind === 'shape' ? [point, point] : [point] };
      strokesRef.current[index] = stroke;
      drawingRef.current = { stroke, replacing: true };
      select(null);
      paint();
      return true;
    }
    const pixel = canvas.width / canvas.getBoundingClientRect().width;
    let index = -1;
    if (hand === 'select' || hand === 'text') {
      index = strokesRef.current.length - 1;
      while (index >= 0 && !touchesStroke(strokesRef.current[index], point, 10 * pixel)) index--;
    }
    if (hand === 'select' || (hand === 'text' && strokesRef.current[index]?.kind === 'text')) {
      const selectedStroke = selection.current;
      if (selectedStroke) {
        const resize = resizeAt(selectedStroke, point, pixel);
        const index = strokesRef.current.indexOf(selectedStroke);
        if (resize && index >= 0) {
          moving.current = { index, origin: point, stroke: selectedStroke, changed: false, resize };
          return true;
        }
      }
      const stroke = strokesRef.current[index];
      select(stroke ?? null);
      if (!stroke) return false;
      moving.current = { index, origin: point, stroke, changed: false };
      return true;
    }
    select(null);
    // A selection that WebKit already made outlives the gesture that made it and
    // keeps growing with the next stroke, so the picture stays washed blue while
    // the pen writes over it. The pen owns the surface: taking the sheet drops
    // whatever was highlighted.
    dropSelection();
    if (hand === 'text') {
      openDraft(canvas, point);
      return true;
    }
    remember();
    if (hand === 'eraser') {
      erasingRef.current = { erased: false };
      erase(point, canvas);
      announce();
      return true;
    }
    const stroke: Stroke = {
      kind: hand === 'pen' ? 'pen' : 'shape',
      figure: hand === 'ellipse' || hand === 'triangle' ? hand : undefined,
      color: ink,
      width: strokeWidthFor(canvas.width, canvas.height, scale),
      points: hand === 'pen' ? [point] : [point, point],
    };
    strokesRef.current.push(stroke);
    drawingRef.current = { stroke, replacing: false };
    const context = canvas.getContext('2d');
    if (context && hand === 'pen') paintStroke(context, stroke);
    announce();
    return true;
  }

  function continueStroke(clientX: number, clientY: number): boolean {
    const canvas = canvasRef.current;
    if (!pen.current.active || !canvas || !busy()) return false;
    const point = canvasPoint(canvas, clientX, clientY);
    if (!point) return false;
    const drag = moving.current;
    if (drag) {
      const dx = point.x - drag.origin.x;
      const dy = point.y - drag.origin.y;
      if (!drag.changed) {
        if (!dx && !dy) return true;
        remember();
        drag.changed = true;
      }
      const moved = drag.resize
        ? resizeMark(drag.stroke, drag.resize, dx, dy)
        : { ...drag.stroke, points: drag.stroke.points.map(({ x, y }) => ({ x: x + dx, y: y + dy })) };
      strokesRef.current[drag.index] = moved;
      select(moved);
      paint();
      return true;
    }
    if (erasingRef.current) {
      erase(point, canvas);
      return true;
    }
    const stroke = drawingRef.current?.stroke;
    if (!stroke) return false;
    if (stroke.kind === 'shape') {
      stroke.points[1] = point;
      paint();
      return true;
    }
    stroke.points.push(point);
    const context = canvas.getContext('2d');
    if (context) paintTail(context, stroke);
    return true;
  }

  function stopStroke(): boolean {
    if (moving.current) {
      if (moving.current.changed) future.current = [];
      moving.current = null;
      announce();
      return true;
    }
    const pass = erasingRef.current;
    if (pass) {
      erasingRef.current = null;
      // A pass that touched nothing changed nothing, so it leaves no step to undo.
      if (pass.erased) future.current = [];
      else strokesRef.current = past.current.pop()?.strokes ?? strokesRef.current;
      announce();
      return true;
    }
    if (!drawingRef.current) return false;
    const { stroke, replacing } = drawingRef.current;
    drawingRef.current = null;
    const [from, to] = stroke.points;
    const emptyShape = stroke.kind === 'shape' && to && Math.abs(to.x - from.x) < 2 && Math.abs(to.y - from.y) < 2;
    if (emptyShape || (replacing && !to)) {
      strokesRef.current = past.current.pop()?.strokes ?? [];
    } else {
      future.current = [];
    }
    repaint();
    return true;
  }

  // Replace only the picked mark. Older sheets still own their original strokes.
  function editSelection(change: Partial<MarkStyle> | null, continuing = false) {
    const stroke = selection.current;
    const canvas = canvasRef.current;
    if (!stroke || !canvas || busy()) return;
    const index = strokesRef.current.indexOf(stroke);
    if (index < 0) return;
    const next = change && {
      ...stroke,
      color: change.color ?? stroke.color,
      width: change.fontSize !== undefined && stroke.kind === 'text'
        ? change.fontSize / TEXT_SIZE_PER_WIDTH
        : change.size === undefined ? stroke.width : strokeWidthFor(canvas.width, canvas.height, change.size),
    };
    if (next && next.width === stroke.width && next.color === stroke.color) return;
    if (!continuing) remember();
    future.current = [];
    if (next) strokesRef.current[index] = next;
    else strokesRef.current.splice(index, 1);
    select(next);
    repaint();
  }

  useImperativeHandle(
    ref,
    (): AnnotationSurface => ({
      deselect() { select(null); },
      editText() {
        const label = selection.current;
        const canvas = canvasRef.current;
        if (!canvas || label?.kind !== 'text' || busy()) return;
        select(null);
        dropSelection();
        openDraft(canvas, label.points[0], label);
      },
      deleteSelection() { editSelection(null); },
      styleSelection: editSelection,
      fit(width, height) {
        select(null);
        moving.current = null;
        const canvas = canvasRef.current;
        if (!canvas || !width || !height) return;
        if (canvas.width === width && canvas.height === height) return;
        canvas.width = width;
        canvas.height = height;
        source.current = null;
        strokesRef.current = [];
        past.current = [];
        future.current = [];
        drawingRef.current = null;
        erasingRef.current = null;
        draftRef.current = null;
        setDraft(null);
        announce();
      },
      crop(x, y, width, height, url, flattened) {
        const canvas = canvasRef.current;
        if (!canvas) return;
        past.current.push(snapshot());
        source.current = url;
        // A rotated or mirrored crop already contains the ink, including text.
        strokesRef.current = flattened ? [] : strokesRef.current.map((stroke) => ({
          ...stroke,
          points: stroke.points.map((point) => ({ x: point.x - x, y: point.y - y })),
        }));
        canvas.width = width;
        canvas.height = height;
        future.current = [];
        select(null);
        repaint();
      },
      undo() {
        select(null);
        if (busy()) return;
        commitDraft();
        const previous = past.current.pop();
        if (previous) restore(previous, future.current);
      },
      redo() {
        select(null);
        if (busy()) return;
        const next = future.current.pop();
        if (next) restore(next, past.current);
      },
      clear() {
        source.current = null;
        select(null);
        moving.current = null;
        past.current = [];
        future.current = [];
        strokesRef.current = [];
        drawingRef.current = null;
        erasingRef.current = null;
        draftRef.current = null;
        setDraft(null);
        repaint();
      },
      cancelStroke() {
        if (!busy()) return;
        const drag = moving.current;
        moving.current = null;
        select(null);
        if (drag && !drag.changed) return;
        drawingRef.current = null;
        erasingRef.current = null;
        strokesRef.current = past.current.pop()?.strokes ?? [];
        repaint();
      },
      beginAt(clientX, clientY) {
        return startStroke(clientX, clientY);
      },
      extendTo(clientX, clientY) {
        continueStroke(clientX, clientY);
      },
      endStroke() {
        stopStroke();
      },
      canvas: () => canvasRef.current,
    }),
    [],
  );

  // Leaving the text tool, or the editor, keeps what was typed.
  useCommitOnToolChange(active, tool, commitDraft);

  function begin(event: ReactPointerEvent<HTMLCanvasElement>): void {
    const canvas = canvasRef.current;
    if (event.defaultPrevented || !event.isPrimary || !canvas) return;
    // An owner may have started this very stroke in the capture phase; then the
    // sheet has nothing to add and must not steal the pointer capture either.
    if (!startStroke(event.clientX, event.clientY)) return;
    event.preventDefault();
    canvas.setPointerCapture(event.pointerId);
  }

  function extend(event: ReactPointerEvent<HTMLCanvasElement>): void {
    // A second finger is a pinch, not the pen: never swallow its move, or the
    // container never sees the two points it needs to compute the pinch.
    if (!event.isPrimary) return;
    if (continueStroke(event.clientX, event.clientY)) event.preventDefault();
  }

  function finish(event: ReactPointerEvent<HTMLCanvasElement>): void {
    // A second finger lifting is a pinch ending, not the pen: never swallow it.
    if (!event.isPrimary) return;
    if (stopStroke()) event.preventDefault();
  }

  function typed(event: ReactKeyboardEvent<HTMLTextAreaElement>): void {
    if (event.nativeEvent.isComposing) return;
    if (event.key === 'Escape') {
      event.preventDefault();
      event.stopPropagation();
      draftRef.current = null;
      setDraft(null);
      paint();
    } else if (event.key === 'Enter' && !event.shiftKey) {
      event.preventDefault();
      commitDraft();
    }
  }

  function changeText(text: string) {
    if (!draft) return;
    const next = { ...draft, text };
    draftRef.current = next;
    paint();
    setDraft(next);
  }
  return { canvasRef, begin, extend, finish, selected, draft, changeText, typed, commitDraft };
}

function useCommitOnToolChange(active: boolean, tool: Tool, commit: () => void) {
  const finish = useEffectEvent(commit);
  useEffect(() => {
    finish();
  }, [active, tool]);
}

export function AnnotationLayer(props: AnnotationProps) {
  const { active, tool = 'pen', zoom = 1, className = '', label = 'Drawing layer' } = props;
  const { canvasRef, begin, extend, finish, selected, draft, changeText, typed, commitDraft } = useAnnotationSurface(props);
  const cursor =
    tool === 'select' ? 'pointer-events-none' : tool === 'text' ? 'cursor-text' : 'cursor-crosshair';

  // A PEN IS NEVER A SELECTION.
  //
  // Reported from an iPad: circles drew fine, but HANDWRITING selected the
  // picture instead of writing on it. Letters are many short, quick strokes in
  // one small patch, which is exactly what WebKit's own touch recogniser reads
  // as tap-tap-drag — the gesture that selects — and `touch-action` and a
  // cancelled `pointerdown` do not speak to it. Selection needs SELECTABLE
  // content under the touch, so the sheet declares it has none, and the
  // callout that a paused letter would otherwise raise is refused with it.
  return (
    <>
      <canvas
        ref={canvasRef}
        aria-label={label}
        data-annotation={active ? 'active' : 'idle'}
        className={`[touch-action:none] select-none [-webkit-touch-callout:none] ${active ? `pointer-events-auto ${cursor}` : 'pointer-events-none'} ${className}`}
        onPointerDown={begin}
        onPointerMove={extend}
        onPointerUp={finish}
        onPointerCancel={finish}
      />
      {selected && active && (tool === 'select' || tool === 'text') && (
        <SelectionBox {...selected} zoom={zoom} />
      )}
      {draft ? (
        <Input multiline bare
          aria-label="Text on image"
          rows={1}
          wrap="off"
          value={draft.text}
          ref={(field) => field?.focus({ preventScroll: true })}
          onChange={(event) => changeText(event.target.value)}
          onKeyDown={typed}
          onBlur={commitDraft}
          onPointerDown={(event) => event.stopPropagation()}
          className="absolute z-10 m-0 min-w-24 resize-none overflow-hidden border-0 select-text bg-transparent p-0 outline outline-1 outline-dashed outline-current [field-sizing:content]"
          style={{
            left: draft.left,
            top: draft.top,
            color: draft.color,
            caretColor: draft.color,
            font: textFont(draft.screenSize),
            lineHeight: ANNOTATION_LINE_HEIGHT,
            WebkitTextFillColor: 'transparent',
          }}
        />
      ) : null}
    </>
  );
}

const corners = ['nw', 'ne', 'sw', 'se'] as const;
type Resize = { anchor: Point; span: Point; direction: Point };

function markBounds(stroke: Stroke): Rect {
  let left = Infinity, top = Infinity, right = -Infinity, bottom = -Infinity;
  for (const { x, y } of stroke.points) {
    left = Math.min(left, x);
    right = Math.max(right, x);
    top = Math.min(top, y);
    bottom = Math.max(bottom, y);
  }
  if (stroke.kind === 'text') {
    const lines = (stroke.text ?? '').split('\n');
    right += Math.max(...lines.map((line) => line.length)) * textSizeFor(stroke) * 0.6;
    bottom += lines.length * textSizeFor(stroke) * ANNOTATION_LINE_HEIGHT;
  }
  return { x: left, y: top, width: right - left, height: bottom - top };
}

/** Pick the nearest corner in screen space, even for narrow strokes. */
function resizeAt(stroke: Stroke, point: Point, pixel: number): Resize | undefined {
  let reach = 12 * pixel;
  const box = markBounds(stroke);
  // Reserve the centre of even a tiny mark for moving it.
  if (Math.hypot(point.x - box.x - box.width / 2, point.y - box.y - box.height / 2) < reach / 2) return;
  let nearest: Resize | undefined;
  const xPad = Math.max(stroke.width / 2, reach - box.width / 2);
  const yPad = Math.max(stroke.width / 2, reach - box.height / 2);
  for (const corner of corners) {
    const east = corner[1] === 'e';
    const south = corner[0] === 's';
    const x = box.x + (east ? box.width + xPad : -xPad);
    const y = box.y + (south ? box.height + yPad : -yPad);
    const distance = Math.hypot(point.x - x, point.y - y);
    if (distance > reach) continue;
    reach = distance;
    nearest = {
      direction: { x: east ? 1 : -1, y: south ? 1 : -1 },
      anchor: { x: box.x + (east ? 0 : box.width), y: box.y + (south ? 0 : box.height) },
      span: { x: east ? box.width : -box.width, y: south ? box.height : -box.height },
    };
  }
  return nearest;
}

/** Always transform the original points so a drag cannot accumulate rounding errors. */
function resizeMark(stroke: Stroke, { anchor, span, direction }: Resize, dx: number, dy: number): Stroke {
  const length = span.x ** 2 + span.y ** 2;
  if (!length) {
    const width = Math.max(1, stroke.width + dx * direction.x + dy * direction.y);
    return { ...stroke, width };
  }
  const factor = Math.max(0.01, 1 + (dx * span.x + dy * span.y) / length);
  const text = stroke.kind === 'text';
  const width = text ? Math.max(2, stroke.width * factor) : stroke.width;
  const sx = text ? width / stroke.width : span.x ? Math.max(0.01, 1 + dx / span.x) : 1;
  const sy = text ? width / stroke.width : span.y ? Math.max(0.01, 1 + dy / span.y) : 1;
  return {
    ...stroke, width,
    points: stroke.points.map(({ x, y }) => ({
      x: anchor.x + (x - anchor.x) * sx,
      y: anchor.y + (y - anchor.y) * sy,
    })),
  };
}

function SelectionBox({ stroke, width, height, zoom }: { stroke: Stroke; width: number; height: number; zoom: number }) {
  const box = markBounds(stroke);
  return (
    <div data-slot="selection-box" role="img" aria-label="Selected annotation" className="pointer-events-none absolute -translate-x-1/2 -translate-y-1/2 outline-accent" style={{
      left: ((box.x + box.width / 2) / width) * 100 + '%',
      top: ((box.y + box.height / 2) / height) * 100 + '%',
      width: ((box.width + stroke.width) / width) * 100 + '%',
      height: ((box.height + stroke.width) / height) * 100 + '%',
      minWidth: 24 / zoom,
      minHeight: 24 / zoom,
      outlineStyle: 'solid',
      outlineWidth: 1 / zoom,
    }}>
      {corners.map((corner) => (
        <span key={corner} data-handle={corner} aria-hidden="true"
          className="pointer-events-auto absolute grid size-6 -translate-x-1/2 -translate-y-1/2 place-items-center"
          style={{
            top: corner[0] === 'n' ? 0 : '100%',
            left: corner[1] === 'w' ? 0 : '100%',
            cursor: corner + '-resize',
            transform: `scale(${1 / zoom})`,
          }}>
          <span className="size-2 border border-panel bg-accent" />
        </span>
      ))}
    </div>
  );
}

const TOOLS: { tool: Tool; label: string; icon: ReactNode }[] = [
  { tool: 'select', label: 'Move', icon: <SelectToolIcon className="size-(--icon-action)" /> },
  { tool: 'pen', label: 'Pen', icon: <PenToolIcon className="size-(--icon-action)" /> },
  { tool: 'text', label: 'Text', icon: <TextToolIcon className="size-(--icon-action)" /> },
  { tool: 'shape', label: 'Rectangle', icon: null },
  { tool: 'eraser', label: 'Eraser', icon: <EraserToolIcon className="size-(--icon-action)" /> },
];

const CHOSEN = 'aria-pressed:text-accent-ink';

const figures = [
  { tool: 'shape', label: 'Rectangle', path: 'M2 3H22V21H2Z' },
  { tool: 'ellipse', label: 'Ellipse', path: 'M22 12a10 10 0 1 1-20 0a10 10 0 1 1 20 0' },
  { tool: 'triangle', label: 'Triangle', path: 'M12 3L22 20H2Z' },
] as const;

type ToolPickerProps = {
  tool: Tool;
  onTool: (tool: Tool) => void;
  shapesOpen: boolean;
  onShapes: () => void;
};

function ShapePicker({ tool, onTool, shapesOpen, onShapes }: ToolPickerProps) {
  const timer = useRef<number | undefined>(undefined);
  const [lastShape, setLastShape] = useState<(typeof figures)[number]>(figures[0]);
  const current = figures.find((item) => item.tool === tool) ?? lastShape;
  const stop = () => window.clearTimeout(timer.current);
  useEffect(() => () => window.clearTimeout(timer.current), []);
  return (
    <div className="relative icon-row">
      <Button
        type="button" size="icon" variant="outline" className={CHOSEN}
        nativeClick aria-label={current.label} title="Choose shape" aria-expanded={shapesOpen} aria-pressed={tool === current.tool}
        onPointerDown={() => { stop(); timer.current = window.setTimeout(onShapes, 400); }}
        onPointerUp={stop} onPointerCancel={stop} onPointerLeave={stop}
        onContextMenu={(event) => { event.preventDefault(); onShapes(); }}
        onClick={onShapes}
      >
        <svg viewBox="0 0 24 24" className="size-(--icon-row)" fill="none" stroke="currentColor" strokeWidth="2"><path d={current.path} /></svg>
      </Button>
      {shapesOpen && (
        <DropdownMenuContent size="sm" label="Shapes" style={{ width: COMPACT_MENU.width }}
          className="absolute top-full left-1/2 z-30 mt-(--layout-xxl) max-w-[80cqw] -translate-x-1/2">
          {figures.map((item) => (
            <DropdownMenuItem key={item.tool} size="sm" className={COMPACT_MENU.item}
              aria-label={item.label} aria-pressed={current === item} onSelect={() => { setLastShape(item); onTool(item.tool); }}>
              <svg aria-hidden="true" viewBox="0 0 24 24" className="size-(--icon-mark) text-dialog-hint" fill="none" stroke="currentColor" strokeWidth="2"><path d={item.path} /></svg>
              {item.label}
              {current === item && <CheckIcon className="ml-auto size-(--icon-mark) text-accent-ink" />}
            </DropdownMenuItem>
          ))}
        </DropdownMenuContent>
      )}
    </div>
  );
}

/** The hand: one row of tools, the chosen one in the accent ink. */
export function ToolPicker(props: ToolPickerProps) {
  const { tool, onTool } = props;
  return (
    <div role="group" aria-label="Drawing tools" className="flex items-center icon-row">
      {TOOLS.map((item) => item.tool === 'shape' ? (
        <ShapePicker key={item.tool} {...props} />
      ) : (
        <Button
          key={item.tool}
          type="button"
          size="icon"
          variant="outline"
          className={CHOSEN}
          aria-label={item.label}
          title={item.label}
          aria-pressed={tool === item.tool}
          onClick={() => onTool(item.tool)}
        >
          {item.icon}
        </Button>
      ))}
    </div>
  );
}

/** Undo and redo, as one pair. */
export function HistoryButtons({
  canUndo,
  canRedo,
  onUndo,
  onRedo,
}: {
  canUndo: boolean;
  canRedo: boolean;
  onUndo: () => void;
  onRedo: () => void;
}) {
  return (
    <div className="flex items-center icon-row" role="group" aria-label="History">
      <Button
        type="button"
        size="icon"
        variant="outline"
        aria-label="Undo"
        title="Undo (⌘Z / Ctrl+Z)"
        aria-keyshortcuts="Meta+Z Control+Z"
        onClick={onUndo}
        disabled={!canUndo}
      >
        <UndoIcon className="size-(--icon-action)" />
      </Button>
      <Button
        type="button"
        size="icon"
        variant="outline"
        aria-label="Redo"
        title="Redo (⇧⌘Z / Ctrl+Shift+Z / Ctrl+Y)"
        aria-keyshortcuts="Meta+Shift+Z Control+Shift+Z Control+Y"
        onClick={onRedo}
        disabled={!canRedo}
      >
        <RedoIcon className="size-(--icon-action)" />
      </Button>
    </div>
  );
}

export function EditorSlider({
  label, amount, onChange, valueText, min = 0, max = 1, step = 0.001,
}: {
  label: 'Stroke width' | 'Font size';
  amount: number;
  onChange: (value: number, continuing: boolean) => void;
  valueText: string;
  min?: number;
  max?: number;
  step?: number;
}) {
  const dragging = useRef<'start' | 'moving' | null>(null);
  const end = () => { dragging.current = null; };
  return (
    <div title={label} className="flex h-full flex-col items-center gap-(--layout-sm) face-app type-media-detail">
      {label === 'Font size' ? (
        <TextSizeIcon className="size-(--icon-action) shrink-0" />
      ) : (
        <svg aria-hidden="true" className="size-(--icon-row) shrink-0" viewBox="0 0 16 16" fill="none" stroke="currentColor">
          <path d="M1 2.5h14" />
          <path d="M1 7h14" strokeWidth="2" />
          <path d="M1 12.5h14" strokeWidth="3" />
        </svg>
      )}
      <RangeSlider
        className="w-11 min-h-0 flex-1 mouse:min-h-0"
        aria-label={label}
        aria-orientation="vertical"
        aria-valuetext={valueText}
        min={min}
        max={max}
        step={step}
        value={amount}
        onPointerDown={() => { dragging.current = 'start'; }}
        onKeyDown={end}
        onPointerUp={end}
        onPointerCancel={end}
        onLostPointerCapture={end}
        onBlur={end}
        onChange={(event) => {
          onChange(event.currentTarget.valueAsNumber, dragging.current === 'moving');
          if (dragging.current) dragging.current = 'moving';
        }}
      />
      <span className="shrink-0 text-center figures-table">{valueText}</span>
    </div>
  );
}

export function WidthSlider({ size, onSize }: { size: number; onSize: (size: number, continuing: boolean) => void }) {
  return (
    <EditorSlider label="Stroke width" min={0.4} max={4} step={0.1}
      amount={size} onChange={onSize} valueText={size.toFixed(1) + '×'} />
  );
}
