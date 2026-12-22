// @vitest-environment jsdom
import { act, createRef, type RefObject } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { AnnotationLayer, type AnnotationSurface } from './AnnotationLayer';

// The pen used to live inside the image viewer and nowhere else, so annotating
// a PDF page meant opening a full-screen picture dialog. These tests hold the
// layer to being usable ON ITS OWN: mount it over anything, drive it by ref.

declare global {
  var IS_REACT_ACT_ENVIRONMENT: boolean;
}
globalThis.IS_REACT_ACT_ENVIRONMENT = true;

let host: HTMLDivElement;
let root: Root;

beforeEach(() => {
  host = document.createElement('div');
  document.body.append(host);
  root = createRoot(host);
  // jsdom has no 2d context and no pointer capture; the layer must survive both,
  // because a stroke is DATA and the painting is only its shadow.
  HTMLCanvasElement.prototype.getContext = vi.fn(() => null) as never;
  Element.prototype.setPointerCapture = vi.fn();
});

afterEach(() => {
  act(() => root.unmount());
  host.remove();
});

function mount(node: React.ReactNode) {
  act(() => root.render(node));
}

function layer(): HTMLCanvasElement {
  const canvas = host.querySelector('canvas');
  if (!canvas) throw new Error('no annotation layer');
  canvas.getBoundingClientRect = () =>
    ({
      left: 0,
      top: 0,
      width: canvas.width,
      height: canvas.height,
    }) as DOMRect;
  return canvas;
}

function pointer(canvas: HTMLCanvasElement, type: string, x: number, y: number) {
  const event = new MouseEvent(type, { bubbles: true, clientX: x, clientY: y });
  Object.defineProperty(event, 'isPrimary', { value: true });
  Object.defineProperty(event, 'pointerId', { value: 1 });
  act(() => {
    canvas.dispatchEvent(event);
  });
}

function draw(canvas: HTMLCanvasElement, points: [number, number][]) {
  const [first, ...rest] = points;
  if (!first) return;
  pointer(canvas, 'pointerdown', first[0], first[1]);
  for (const [x, y] of rest) pointer(canvas, 'pointermove', x, y);
  pointer(canvas, 'pointerup', 0, 0);
}

function surface(ref: RefObject<AnnotationSurface | null>): AnnotationSurface {
  if (!ref.current) throw new Error('layer did not publish a surface');
  return ref.current;
}

describe('AnnotationLayer', () => {
  it('is inert until it is switched on, so the picture below stays draggable', () => {
    const onStrokesChange = vi.fn();
    mount(<AnnotationLayer active={false} color="#dc2626" onStrokesChange={onStrokesChange} />);
    const canvas = layer();
    draw(canvas, [
      [1, 1],
      [5, 5],
    ]);
    expect(onStrokesChange).not.toHaveBeenCalled();
  });

  it('records one stroke per gesture and reports the count', () => {
    const onStrokesChange = vi.fn();
    const ref = createRef<AnnotationSurface>();
    mount(<AnnotationLayer ref={ref} active color="#dc2626" onStrokesChange={onStrokesChange} />);
    const canvas = layer();
    act(() => surface(ref).fit(200, 100));
    draw(canvas, [
      [10, 10],
      [20, 30],
    ]);
    draw(canvas, [[40, 40]]);
    expect(onStrokesChange).toHaveBeenLastCalledWith(2);
    expect(canvas.width).toBe(200);
    expect(canvas.height).toBe(100);
  });

  it('undoes the last stroke and clears every one', () => {
    const onStrokesChange = vi.fn();
    const ref = createRef<AnnotationSurface>();
    mount(<AnnotationLayer ref={ref} active color="#ffffff" onStrokesChange={onStrokesChange} />);
    const canvas = layer();
    act(() => surface(ref).fit(50, 50));
    draw(canvas, [[1, 1]]);
    draw(canvas, [[2, 2]]);
    act(() => surface(ref).undo());
    expect(onStrokesChange).toHaveBeenLastCalledWith(1);
    act(() => surface(ref).clear());
    expect(onStrokesChange).toHaveBeenLastCalledWith(0);
  });

  // Resizing a canvas wipes it, so the strokes have to go with it — keeping them
  // would leave marks that no longer sit on anything.
  it('drops the drawing when it is fitted to a different picture', () => {
    const onStrokesChange = vi.fn();
    const ref = createRef<AnnotationSurface>();
    mount(<AnnotationLayer ref={ref} active color="#4c9a46" onStrokesChange={onStrokesChange} />);
    act(() => surface(ref).fit(50, 50));
    draw(layer(), [[1, 1]]);
    expect(onStrokesChange).toHaveBeenLastCalledWith(1);
    act(() => surface(ref).fit(80, 20));
    expect(onStrokesChange).toHaveBeenLastCalledWith(0);
  });
});

it('drops the stroke in progress when its owner cancels it', () => {
  const ref = createRef<AnnotationSurface>();
  const onStrokesChange = vi.fn();
  mount(<AnnotationLayer ref={ref} active color="#dc2626" onStrokesChange={onStrokesChange} />);
  const canvas = layer();
  canvas.width = 100;
  canvas.height = 100;
  pointer(canvas, 'pointerdown', 5, 5);
  expect(onStrokesChange).toHaveBeenLastCalledWith(1);
  act(() => surface(ref).cancelStroke());
  expect(onStrokesChange).toHaveBeenLastCalledWith(0);
  // A cancel with no stroke in flight is a no-op, not an erasure.
  pointer(canvas, 'pointerdown', 5, 5);
  pointer(canvas, 'pointerup', 5, 5);
  act(() => surface(ref).cancelStroke());
  expect(onStrokesChange).toHaveBeenLastCalledWith(1);
});

// Regression, reported from an iPad: drawing circles worked, but HANDWRITING on
// the picture selected it instead of writing on it — the many short, quick
// strokes of letters are what WebKit reads as its own tap-drag selection.
it('refuses to be selected, so letters are written and not highlighted', () => {
  mount(<AnnotationLayer active color="#dc2626" />);
  const canvas = layer();

  // And a highlight already on the page does not survive the next stroke.
  const prose = document.createElement('p');
  prose.textContent = 'selected a moment ago';
  document.body.append(prose);
  const range = document.createRange();
  range.selectNodeContents(prose);
  window.getSelection()?.removeAllRanges();
  window.getSelection()?.addRange(range);
  expect(window.getSelection()?.rangeCount).toBe(1);

  canvas.width = 100;
  canvas.height = 100;
  pointer(canvas, 'pointerdown', 5, 5);
  expect(window.getSelection()?.rangeCount).toBe(0);
  prose.remove();
});

// User request: the editor has an eraser, text and a rectangle beside the pen.
describe('the other tools', () => {
  function sheet(tool: 'eraser' | 'text' | 'shape' | 'pen' | 'select' | 'ellipse' | 'triangle', changed = vi.fn(), undo = vi.fn()) {
    const ref = createRef<AnnotationSurface>();
    const render = (hand: typeof tool) =>
      mount(
        <AnnotationLayer
          ref={ref}
          active
          tool={hand}
          color="#ffffff"
          onStrokesChange={changed}
          onUndoChange={undo}
        />,
      );
    render(tool);
    act(() => surface(ref).fit(200, 200));
    return { ref, canvas: layer(), render };
  }

  it('resizes a selected pen mark from the corner and undoes the resize alone', () => {
    const { ref, canvas, render } = sheet('pen');
    draw(canvas, [[20, 40], [100, 60]]);
    render('select');
    draw(canvas, [[60, 50]]);
    const box = () => host.querySelector<HTMLElement>('[aria-label="Selected annotation"]')!;
    expect(box().querySelectorAll('[data-handle]')).toHaveLength(4);
    const before = box().style.width;
    draw(canvas, [[102, 62], [122, 72], [142, 82]]);
    expect(parseFloat(box().style.width)).toBeCloseTo(parseFloat(before) + 20);
    act(() => surface(ref).undo());
    draw(canvas, [[60, 50]]);
    expect(box().style.width).toBe(before);
    act(() => surface(ref).redo());
    draw(canvas, [[80, 60]]);
    expect(parseFloat(box().style.width)).toBeCloseTo(parseFloat(before) + 20);
  });

  it('gives a dot distinct handles and cancels a resize when a pinch starts', () => {
    const { ref, canvas, render } = sheet('pen');
    draw(canvas, [[80, 80]]);
    render('select');
    draw(canvas, [[80, 80]]);
    const box = () => host.querySelector<HTMLElement>('[aria-label="Selected annotation"]')!;
    expect(box().style.minHeight).toBe('24px');
    const before = box().style.width;
    pointer(canvas, 'pointerdown', 68, 68);
    pointer(canvas, 'pointermove', 48, 48);
    expect(parseFloat(box().style.width)).toBeGreaterThan(parseFloat(before));
    act(() => surface(ref).cancelStroke());
    draw(canvas, [[80, 80]]);
    expect(box().style.width).toBe(before);
  });

  it('erases the mark it touches, and undo puts it back', () => {
    const changed = vi.fn();
    const { ref, canvas, render } = sheet('pen', changed);
    draw(canvas, [
      [10, 10],
      [100, 10],
    ]);
    render('eraser');
    draw(layer(), [[50, 12]]);
    expect(changed).toHaveBeenLastCalledWith(0);
    act(() => surface(ref).undo());
    expect(changed).toHaveBeenLastCalledWith(1);
  });

  it('leaves nothing to undo after an eraser pass that touched nothing', () => {
    const undo = vi.fn();
    const { canvas } = sheet('eraser', vi.fn(), undo);
    draw(canvas, [[50, 50]]);
    expect(undo).toHaveBeenLastCalledWith(false);
  });

  it.each(['select', 'text'] as const)('edits a label in place from the selection menu with %s', (tool) => {
    const changed = vi.fn();
    const { canvas, render, ref } = sheet('text', changed);
    const fillText = vi.fn();
    vi.mocked(canvas.getContext).mockReturnValue({ fillText, clearRect: vi.fn() } as unknown as CanvasRenderingContext2D);
    const tap = () => draw(canvas, [[32, 35]]);
    const edit = (value: string, key: string) => {
      const field = host.querySelector('textarea')!;
      act(() => {
        Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')!.set!.call(field, value);
        field.dispatchEvent(new Event('input', { bubbles: true }));
        field.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true }));
      });
    };
    draw(canvas, [[20, 30]]);
    edit('Original', 'Enter');
    render(tool);
    const reopen = (value: string) => {
      tap();
      fillText.mockClear();
      act(() => surface(ref).editText());
      expect(fillText).toHaveBeenLastCalledWith(value, 20, 30);
      const field = host.querySelector('textarea');
      expect(field).toHaveValue(value);
      expect(field).toHaveFocus();
      expect(field?.style.left).toBe('10%');
    };
    reopen('Original');
    edit('Changed', 'Enter');
    expect(changed).toHaveBeenLastCalledWith(1);
    reopen('Changed');
    edit('Discard', 'Escape');
    reopen('Changed');
    edit('Changed', 'Enter');
    act(() => surface(ref).undo());
    reopen('Original');
  });

  it.each(['Enter', 'tool change'])('writes text where the sheet was tapped on %s', (action) => {
    const changed = vi.fn();
    const { canvas, render } = sheet('text', changed);
    pointer(canvas, 'pointerdown', 20, 30);
    const field = host.querySelector('textarea');
    if (!field) throw new Error('no text field');
    expect(field.style.left).toBe('10%');
    expect(field.style.top).toBe('15%');
    act(() => {
      const set = Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set;
      set?.call(field, 'look here');
      field.dispatchEvent(new Event('input', { bubbles: true }));
    });
    if (action === 'Enter') {
      act(() => {
        field.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
      });
    } else {
      render('pen');
    }
    expect(host.querySelector('textarea')).toBeNull();
    expect(changed).toHaveBeenLastCalledWith(1);
  });

  it.each(['ellipse', 'triangle'] as const)('keeps a %s editable across crop and restore', (tool) => {
    const { ref, canvas, render } = sheet(tool);
    draw(canvas, [[40, 50], [160, 150]]);
    act(() => surface(ref).crop(20, 30, 160, 140, 'crop'));
    render('select');
    draw(canvas, [[80, 20], [90, 30]]);
    expect(host.querySelector('[aria-label="Selected annotation"]')).toBeVisible();
    act(() => surface(ref).undo());
    expect(canvas.width).toBe(160);
    act(() => surface(ref).undo());
    expect(canvas.width).toBe(200);
    draw(canvas, [[100, 50]]);
    expect(host.querySelector('[aria-label="Selected annotation"]')).toBeVisible();
  });

  it('steps through successive crops and strokes on the same timeline', () => {
    const { ref, canvas } = sheet('pen');
    draw(canvas, [[10, 10], [50, 50]]);
    const layer = surface(ref);
    act(() => layer.crop(10, 10, 160, 140, 'first'));
    act(() => layer.crop(5, 5, 90, 80, 'second'));
    act(() => layer.undo());
    expect(canvas.width).toBe(160);
    act(() => layer.undo());
    expect(canvas.width).toBe(200);
    act(() => layer.redo());
    expect(canvas.width).toBe(160);
    draw(canvas, [[10, 10], [20, 20]]);
    act(() => layer.redo());
    expect(canvas.width).toBe(160);
  });

  it('draws a rectangle from a drag, and drops a tap that made no box', () => {
    const changed = vi.fn();
    const { canvas } = sheet('shape', changed);
    draw(canvas, [
      [10, 10],
      [60, 40],
    ]);
    expect(changed).toHaveBeenLastCalledWith(1);
    draw(canvas, [[80, 80]]);
    expect(changed).toHaveBeenLastCalledWith(1);
  });
});
