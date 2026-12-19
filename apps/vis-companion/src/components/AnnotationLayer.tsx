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
  PEN_COLORS,
  canvasPoint,
  paintStroke,
  paintTail,
  repaintStrokes,
  strokeWidthFor,
  textFont,
  textSizeFor,
  touchesStroke,
  type Stroke,
  type Tool,
} from '../lib/annotate';
import type { Point } from '../lib/zoom-pan';
import {
  EraserToolIcon,
  PenToolIcon,
  RedoIcon,
  SearchIcon,
  SelectToolIcon,
  TextToolIcon,
  UndoIcon,
} from './icons';
import { Button } from '@/components/ui/button';
import { cn } from '@/lib/utils';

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

/** What an owner may ask of the layer it mounted. */
export interface AnnotationSurface {
  /** Match a picture's own pixel grid. Resizing a canvas erases it, so this clears. */
  fit(width: number, height: number): void;
  crop(x: number, y: number, width: number, height: number): void;
  undoCrop(): void;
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
  at: Point;
  color: string;
  width: number;
  left: string;
  top: string;
  /** The font size on screen, in the layout pixels of the sheet. */
  screenSize: number;
  text: string;
}

export function AnnotationLayer({
  ref,
  active,
  color,
  tool = 'pen',
  size = 1,
  className = '',
  label = 'Drawing layer',
  onStrokesChange,
  onUndoChange,
  onRedoChange,
}: {
  ref?: Ref<AnnotationSurface>;
  /** Off, the sheet is inert and every pointer reaches the picture below it. */
  active: boolean;
  /** A CSS colour. */
  color: string;
  tool?: Tool;
  /** The width slider: 1 is the nib the picture's size gives. */
  size?: number;
  className?: string;
  label?: string;
  /** How many marks exist now — an owner enables Apply with it. */
  onStrokesChange?: (count: number) => void;
  onUndoChange?: (available: boolean) => void;
  onRedoChange?: (available: boolean) => void;
}) {
  const canvasRef = useRef<HTMLCanvasElement | null>(null);
  const original = useRef<{ width: number; height: number; strokes: Stroke[] } | null>(null);
  const strokesRef = useRef<Stroke[]>([]);
  const moving = useRef<{ index: number; origin: Point; stroke: Stroke; changed: boolean } | null>(null);
  const [selected, setSelected] = useState<{ stroke: Stroke; width: number; height: number } | null>(null);
  function select(stroke: Stroke | null) {
    const canvas = canvasRef.current;
    setSelected(stroke && canvas ? { stroke, width: canvas.width, height: canvas.height } : null);
  }
  const past = useRef<Stroke[][]>([]);
  const future = useRef<Stroke[][]>([]);
  // The gesture in flight: a pen or shape mark, or an eraser pass.
  const drawingRef = useRef<Stroke | null>(null);
  const erasingRef = useRef<{ erased: boolean } | null>(null);
  const [draft, setDraft] = useState<Draft | null>(null);
  const draftRef = useRef<Draft | null>(null);
  const callbacks = useRef({ onStrokesChange, onUndoChange, onRedoChange });
  // Read by the imperative surface, which is built once: a pointer that arrives
  // from an owner must use the pen this render holds, not the first one.
  const pen = useRef({ active, color, tool, size });
  useEffect(() => {
    callbacks.current = { onStrokesChange, onUndoChange, onRedoChange };
    pen.current = { active, color, tool, size };
  });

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
    if (canvas && context) repaintStrokes(context, canvas, strokesRef.current);
  }

  function repaint(): void {
    paint();
    announce();
  }

  /** Keep the sheet as it is now, so the next change can be undone. */
  function remember(): void {
    past.current.push(strokesRef.current);
    strokesRef.current = [...strokesRef.current];
  }

  function commitDraft(): void {
    const current = draftRef.current;
    draftRef.current = null;
    setDraft(null);
    const text = current?.text.trim();
    if (!current || !text) return;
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

  function openDraft(canvas: HTMLCanvasElement, point: Point): void {
    const at = {
      x: Math.min(Math.max(point.x, 0), canvas.width),
      y: Math.min(Math.max(point.y, 0), canvas.height),
    };
    const width = strokeWidthFor(canvas.width, canvas.height, pen.current.size);
    const ratio = canvas.clientWidth && canvas.width ? canvas.clientWidth / canvas.width : 1;
    const next: Draft = {
      at,
      left: `${(at.x / canvas.width) * 100}%`,
      top: `${(at.y / canvas.height) * 100}%`,
      color: pen.current.color,
      width,
      screenSize: textSizeFor({ width }) * ratio,
      text: '',
    };
    draftRef.current = next;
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
    if (hand === 'select') {
      const radius = 10 * canvas.width / canvas.getBoundingClientRect().width;
      let index = strokesRef.current.length - 1;
      while (index >= 0 && !touchesStroke(strokesRef.current[index], point, radius)) index--;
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
    commitDraft();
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
    drawingRef.current = stroke;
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
      const moved = { ...drag.stroke, points: drag.stroke.points.map(({ x, y }) => ({ x: x + dx, y: y + dy })) };
      strokesRef.current[drag.index] = moved;
      select(moved);
      paint();
      return true;
    }
    if (erasingRef.current) {
      erase(point, canvas);
      return true;
    }
    const stroke = drawingRef.current;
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
      else strokesRef.current = past.current.pop() ?? strokesRef.current;
      announce();
      return true;
    }
    const stroke = drawingRef.current;
    if (!stroke) return false;
    drawingRef.current = null;
    const [from, to] = stroke.points;
    if (stroke.kind === 'shape' && to && Math.abs(to.x - from.x) < 2 && Math.abs(to.y - from.y) < 2) {
      strokesRef.current = past.current.pop() ?? [];
    } else {
      future.current = [];
    }
    repaint();
    return true;
  }

  useImperativeHandle(
    ref,
    (): AnnotationSurface => ({
      fit(width, height) {
        select(null);
        moving.current = null;
        const canvas = canvasRef.current;
        if (!canvas || !width || !height) return;
        if (canvas.width === width && canvas.height === height) return;
        canvas.width = width;
        canvas.height = height;
        strokesRef.current = [];
        past.current = [];
        future.current = [];
        drawingRef.current = null;
        erasingRef.current = null;
        draftRef.current = null;
        setDraft(null);
        announce();
      },
      crop(x, y, width, height) {
        const canvas = canvasRef.current;
        if (!canvas) return;
        if (!original.current) original.current = { width: canvas.width, height: canvas.height, strokes: strokesRef.current };
        // Keep the marks editable in the new picture's pixel coordinates.
        strokesRef.current = strokesRef.current.map((stroke) => ({
          ...stroke,
          points: stroke.points.map((point) => ({ x: point.x - x, y: point.y - y })),
        }));
        canvas.width = width;
        canvas.height = height;
        past.current = [];
        future.current = [];
        select(null);
        repaint();
      },
      undoCrop() {
        const canvas = canvasRef.current;
        const saved = original.current;
        if (!canvas || !saved) return;
        original.current = null;
        canvas.width = saved.width;
        canvas.height = saved.height;
        strokesRef.current = saved.strokes;
        past.current = [];
        future.current = [];
        select(null);
        repaint();
      },
      undo() {
        select(null);
        if (busy()) return;
        commitDraft();
        const previous = past.current.pop();
        if (!previous) return;
        future.current.push(strokesRef.current);
        strokesRef.current = previous;
        repaint();
      },
      redo() {
        select(null);
        if (busy()) return;
        const next = future.current.pop();
        if (!next) return;
        past.current.push(strokesRef.current);
        strokesRef.current = next;
        repaint();
      },
      clear() {
        original.current = null;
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
        strokesRef.current = past.current.pop() ?? [];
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
  const finishText = useEffectEvent(commitDraft);
  useEffect(() => {
    if (!active || tool !== 'text') finishText();
  }, [active, tool]);

  function begin(event: ReactPointerEvent<HTMLCanvasElement>): void {
    const canvas = canvasRef.current;
    if (!event.isPrimary || !canvas) return;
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
    if (event.key === 'Escape') {
      event.preventDefault();
      event.stopPropagation();
      draftRef.current = null;
      setDraft(null);
    } else if (event.key === 'Enter' && !event.shiftKey) {
      event.preventDefault();
      commitDraft();
    }
  }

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
      {selected && active && tool === 'select' && (
        <SelectionBox {...selected} />
      )}
      {draft ? (
        <textarea
          aria-label="Text on image"
          rows={1}
          value={draft.text}
          ref={(field) => field?.focus({ preventScroll: true })}
          onChange={(event) => {
            const next = { ...draft, text: event.target.value };
            draftRef.current = next;
            setDraft(next);
          }}
          onKeyDown={typed}
          onBlur={commitDraft}
          onPointerDown={(event) => event.stopPropagation()}
          className="absolute z-10 m-0 min-w-24 resize-none overflow-hidden border border-dashed border-white/60 bg-transparent p-0 leading-[1.2] outline-none [field-sizing:content]"
          style={{
            left: draft.left,
            top: draft.top,
            color: draft.color,
            font: textFont(draft.screenSize),
          }}
        />
      ) : null}
    </>
  );
}

function SelectionBox({ stroke, ...canvas }: { stroke: Stroke; width: number; height: number }) {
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
    bottom += lines.length * textSizeFor(stroke) * 1.2;
  }
  const pad = stroke.width / 2;
  return (
    <div role="img" aria-label="Selected annotation" className="pointer-events-none absolute outline-2 outline-offset-2 outline-accent" style={{
      left: ((left - pad) / canvas.width) * 100 + '%',
      top: ((top - pad) / canvas.height) * 100 + '%',
      width: ((right - left + 2 * pad) / canvas.width) * 100 + '%',
      height: ((bottom - top + 2 * pad) / canvas.height) * 100 + '%',
    }} />
  );
}

const TOOLS: { tool: Tool; label: string; icon: ReactNode }[] = [
  { tool: 'select', label: 'Move', icon: <SelectToolIcon className="size-4" /> },
  { tool: 'pen', label: 'Pen', icon: <PenToolIcon className="size-4" /> },
  { tool: 'text', label: 'Text', icon: <TextToolIcon className="size-4" /> },
  { tool: 'shape', label: 'Rectangle', icon: null },
  { tool: 'eraser', label: 'Eraser', icon: <EraserToolIcon className="size-4" /> },
];

/** The chosen tool, like the chosen colour, is shown by ink, not by a box. */
const CHOSEN = 'aria-pressed:text-accent-ink';

const figures = [
  { tool: 'shape', label: 'Rectangle', path: 'M3 5H21V19H3Z' },
  { tool: 'ellipse', label: 'Ellipse', path: 'M21 12a9 9 0 1 1-18 0a9 9 0 1 1 18 0' },
  { tool: 'triangle', label: 'Triangle', path: 'M12 3L22 20H2Z' },
] as const;

function ShapePicker({ tool, onTool }: { tool: Tool; onTool: (tool: Tool) => void }) {
  const [open, setOpen] = useState(false);
  const root = useRef<HTMLDivElement>(null);
  const timer = useRef<number | undefined>(undefined);
  const current = figures.find((item) => item.tool === tool) ?? figures[0];
  const stop = () => window.clearTimeout(timer.current);
  useEffect(() => {
    const outside = (event: PointerEvent) => {
      if (!root.current?.contains(event.target as Node)) setOpen(false);
    };
    const escape = (event: KeyboardEvent) => {
      if (open && event.key === 'Escape') {
        event.stopImmediatePropagation();
        setOpen(false);
      }
    };
    document.addEventListener('pointerdown', outside);
    window.addEventListener('keydown', escape, true);
    return () => {
      window.clearTimeout(timer.current);
      document.removeEventListener('pointerdown', outside);
      window.removeEventListener('keydown', escape, true);
    };
  }, [open]);
  return (
    <div ref={root} className="relative">
      <Button
        type="button" size="icon" variant="ghost" className={CHOSEN}
        nativeClick aria-label={current.label} title="Choose shape" aria-expanded={open} aria-pressed={tool === current.tool}
        onPointerDown={() => { stop(); timer.current = window.setTimeout(() => setOpen(true), 400); }}
        onPointerUp={stop} onPointerCancel={stop} onPointerLeave={stop}
        onContextMenu={(event) => { event.preventDefault(); setOpen(true); }}
        onClick={() => setOpen(true)}
      >
        <svg viewBox="0 0 24 24" className="size-4" fill="none" stroke="currentColor" strokeWidth="2"><path d={current.path} /></svg>
        <span aria-hidden="true" className="pointer-events-none absolute top-full left-1/2 size-1.5 -translate-x-1/2 rotate-45 border-r border-b" />
      </Button>
      {open && (
        <div role="group" aria-label="Shapes" className="absolute top-full left-1/2 z-30 mt-3 grid w-36 -translate-x-1/2 border border-dialog-edge bg-panel p-1 shadow-float">
          {figures.map((item) => (
            <Button variant="plain" nativeClick type="button" key={item.tool} aria-label={item.label} className="flex h-11 items-center gap-2 px-2 text-sm hover:text-accent-ink"
              onClick={() => { onTool(item.tool); setOpen(false); }}>
              <svg viewBox="0 0 24 24" className="size-4" fill="none" stroke="currentColor" strokeWidth="2"><path d={item.path} /></svg>
              {item.label}
            </Button>
          ))}
        </div>
      )}
    </div>
  );
}

/** The hand: one row of tools, the chosen one in the accent ink. */
export function ToolPicker({ tool, onTool }: { tool: Tool; onTool: (tool: Tool) => void }) {
  return (
    <div role="group" aria-label="Drawing tools" className="flex items-center gap-5 mouse:gap-4">
      {TOOLS.map((item) => item.tool === 'shape' ? (
        <ShapePicker key={item.tool} tool={tool} onTool={onTool} />
      ) : (
        <Button
          key={item.tool}
          type="button"
          size="icon"
          variant="ghost"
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
    <div className="flex items-center gap-5 mouse:gap-4" role="group" aria-label="History">
      <Button
        type="button"
        size="icon"
        variant="ghost"
        aria-label="Undo"
        title="Undo (⌘Z / Ctrl+Z)"
        aria-keyshortcuts="Meta+Z Control+Z"
        onClick={onUndo}
        disabled={!canUndo}
      >
        <UndoIcon className="size-4" />
      </Button>
      <Button
        type="button"
        size="icon"
        variant="ghost"
        aria-label="Redo"
        title="Redo (⇧⌘Z / Ctrl+Shift+Z / Ctrl+Y)"
        aria-keyshortcuts="Meta+Shift+Z Control+Shift+Z Control+Y"
        onClick={onRedo}
        disabled={!canRedo}
      >
        <RedoIcon className="size-4" />
      </Button>
    </div>
  );
}

/** The ink row: a free colour first, then the palette. Square swatches. */
export function ColorPicker({ color, onColor }: { color: string; onColor: (color: string) => void }) {
  const custom = !PEN_COLORS.some((pen) => pen.value === color);
  const ring = 'outline outline-2 outline-offset-2 outline-accent';
  return (
    <div
      role="group"
      aria-label="Pen colours"
      className="flex min-w-0 items-center gap-2 overflow-x-auto px-1.5 py-1.5"
    >
      <label
        title="Custom colour"
        className={cn(
          'relative size-6 shrink-0 cursor-pointer border border-edge-strong bg-[conic-gradient(#ef4444,#f59e0b,#eab308,#22c55e,#06b6d4,#3b82f6,#8b5cf6,#ec4899,#ef4444)] mouse:size-5',
          custom && ring,
        )}
      >
        <input
          type="color"
          aria-label="Custom colour"
          value={custom ? color : '#ffffff'}
          onChange={(event) => onColor(event.target.value)}
          className="absolute inset-0 size-full cursor-pointer opacity-0"
        />
      </label>
      {PEN_COLORS.map((pen) => (
        <Button
          key={pen.value}
          type="button"
          variant="plain"
          nativeClick
          className={cn(
            'size-6 shrink-0 border border-edge-strong focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 mouse:size-5',
            color === pen.value && ring,
          )}
          style={{ backgroundColor: pen.value }}
          onClick={() => onColor(pen.value)}
          aria-label={`${pen.label} pen`}
          title={pen.label}
          aria-pressed={color === pen.value}
        />
      ))}
    </div>
  );
}

/**
 * Phones use a horizontal range. Wide panes have room for a vertical track. `share` is where the thumb sits,
 * 0 at the bottom and 1 at the top; the owner maps it to its own value, so one
 * slider serves a linear nib and a logarithmic zoom. The name sits above the
 * track and the value below it; `top` and `bottom` take the end controls.
 */
export function EditorSlider({
  label,
  share,
  onShare,
  valueText,
  value,
  top,
  bottom,
}: {
  label: string;
  share: number;
  onShare: (share: number) => void;
  /** What a screen reader hears, e.g. "135%". */
  valueText: string;
  /** What is shown under the track; the value text when not given. */
  value?: ReactNode;
  top?: ReactNode;
  bottom?: ReactNode;
}) {
  const trackRef = useRef<HTMLDivElement | null>(null);
  const at = Math.min(1, Math.max(0, share));
  const set = (next: number) => onShare(Math.min(1, Math.max(0, next)));
  const fromPointer = (clientY: number) => {
    const rect = trackRef.current?.getBoundingClientRect();
    if (rect?.height) set(1 - (clientY - rect.top) / rect.height);
  };
  return (
    <div className="flex h-10 items-center gap-2 font-mono text-meta text-dialog-hint @xl:h-auto @xl:w-12 @xl:flex-col">
      {top ? <SearchIcon className="size-4 shrink-0 @xl:hidden" /> : <PenToolIcon className="size-4 shrink-0 @xl:hidden" />}
      <input
        type="range"
        aria-label={label}
        aria-valuetext={valueText}
        className="h-10 min-w-0 flex-1 appearance-auto accent-accent @xl:hidden"
        min={0}
        max={1}
        step={0.001}
        value={at}
        onChange={(event) => set(event.currentTarget.valueAsNumber)}
      />
      <span aria-hidden="true" className="text-center uppercase tracking-[0.06em] @max-xl:hidden">
        {label}
      </span>
      <span className="hidden @xl:contents">{top}</span>
      <div
        role="slider"
        tabIndex={0}
        aria-label={label}
        title={label}
        aria-orientation="vertical"
        aria-valuemin={0}
        aria-valuemax={100}
        aria-valuenow={Math.round(at * 100)}
        aria-valuetext={valueText}
        className="group grid w-8 @max-xl:hidden cursor-ns-resize touch-none justify-items-center py-1.5 focus-visible:outline-none"
        onKeyDown={(event) => {
          const step = event.shiftKey ? 0.1 : 0.02;
          const moves: Record<string, number> = {
            ArrowUp: step,
            ArrowRight: step,
            ArrowDown: -step,
            ArrowLeft: -step,
          };
          if (event.key in moves) {
            event.preventDefault();
            event.stopPropagation();
            set(at + moves[event.key]);
          } else if (event.key === 'Home' || event.key === 'End') {
            event.preventDefault();
            set(event.key === 'Home' ? 0 : 1);
          }
        }}
        onPointerDown={(event) => {
          event.preventDefault();
          event.stopPropagation();
          event.currentTarget.setPointerCapture?.(event.pointerId);
          fromPointer(event.clientY);
        }}
        onPointerMove={(event) => {
          if (event.currentTarget.hasPointerCapture?.(event.pointerId)) fromPointer(event.clientY);
        }}
      >
        <div ref={trackRef} className="relative h-36 w-px bg-edge-strong">
          <div className="absolute inset-x-0 bottom-0 bg-white" style={{ height: `${at * 100}%` }} />
          <div
            className="absolute left-1/2 size-3 -translate-x-1/2 translate-y-1/2 border border-panel bg-white group-focus-visible:outline group-focus-visible:outline-2 group-focus-visible:outline-accent"
            style={{ bottom: `${at * 100}%` }}
          />
        </div>
      </div>
      <span className="hidden @xl:contents">{bottom}</span>
      <span className="tabular-nums">{value ?? valueText}</span>
    </div>
  );
}

const MIN_SIZE = 0.4;
const MAX_SIZE = 4;

/** The nib: up is wider. */
export function WidthSlider({ size, onSize }: { size: number; onSize: (size: number) => void }) {
  return (
    <EditorSlider
      label="Stroke width"
      share={(size - MIN_SIZE) / (MAX_SIZE - MIN_SIZE)}
      onShare={(share) => onSize(Math.round((MIN_SIZE + share * (MAX_SIZE - MIN_SIZE)) * 10) / 10)}
      valueText={`${size.toFixed(1)}×`}
    />
  );
}
