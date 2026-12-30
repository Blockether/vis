// @vitest-environment jsdom
import { Capacitor } from '@capacitor/core';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { AttachImageContext } from '@/lib/attach-image';
import { ExpandableImage, ImageViewer } from './ImageViewer';
import { MediaCarousel, MediaTile } from '@/components/MediaCarousel/MediaCarousel';

// The viewer is now a COMPOSITION: the geometry comes from `lib/zoom-pan`, the
// strokes from `AnnotationLayer`, the sheets from `lib/image-share`. These
// tests hold the seams together — that the readout really reflects the shared
// zoom maths, and that the pen the whole app shares is the pen this dialog
// mounts.

globalThis.IS_REACT_ACT_ENVIRONMENT = true;

let root: Root;
let host: HTMLDivElement;

beforeEach(() => {
  host = document.createElement('div');
  document.body.append(host);
  root = createRoot(host);
  HTMLCanvasElement.prototype.getContext = vi.fn(() => null) as never;
  act(() =>
    root.render(
      <ImageViewer
        src="blob:picture"
        name="chart.png"
        onApply={() => undefined}
        onClose={() => undefined}
      />,
    ),
  );
});

afterEach(() => {
  act(() => root.unmount());
  host.remove();
});

function control(label: string): HTMLButtonElement {
  const button = document.querySelector<HTMLButtonElement>(`button[aria-label="${label}"]`);
  if (!button) throw new Error(`no control labelled ${label}`);
  return button;
}

function zoomPercent() {
  const view = document.querySelector<HTMLElement>('[data-slot="viewer-stage"] .transform-gpu')!;
  const scale = view.style.transform.match(/scale\(([^)]+)\)/)?.[1];
  return Math.round(Number(scale ?? 1) * 100);
}

function wheelZoom(deltaY: number) {
  const stage = document.querySelector('[data-slot="viewer-stage"]')!;
  act(() => { stage.dispatchEvent(new WheelEvent('wheel', { deltaY, cancelable: true })); });
}

function named(text: string): HTMLButtonElement {
  const button = [...document.querySelectorAll('button')].find(
    (candidate) => candidate.getAttribute('aria-label') === text || candidate.textContent === text,
  );
  if (!button) throw new Error(`no button named ${text}`);
  return button;
}

describe('ImageViewer', () => {
  it('keeps a gallery picture read-only', () => {
    act(() =>
      root.render(
        <ImageViewer
          src="blob:one"
          name="one.png"
          pictures={[
            { src: 'blob:one', name: 'one.png' },
            { src: 'blob:two', name: 'two.png' },
          ]}
          onClose={() => undefined}
        />,
      ),
    );
    expect(document.querySelector('[aria-label="Pen"]')).toBeNull();
    act(() => window.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowRight' })));
    expect(document.querySelector('[aria-label="Pen"]')).toBeNull();
  });

  // User request: the editor opens over the session pane, not the whole
  // window, so the session list stays in reach beside it.
  it('opens inside the session pane', () => {
    const pane = document.createElement('div');
    pane.setAttribute('data-session-surface', '');
    document.body.append(pane);
    act(() => root.render(<ImageViewer src="blob:one" name="one.png" onClose={() => undefined} />));
    const dialog = document.querySelector('dialog[open]');
    expect(dialog?.parentElement).toBe(pane);
    expect(dialog?.className).toMatch(/\babsolute\b/);
    act(() => root.render(<></>));
    pane.remove();
  });

  // The position reads under the title and the footer arrows step, so a
  // gallery is walkable without knowing the swipe.
  it('steps a gallery with the footer arrows', () => {
    act(() =>
      root.render(
        <ImageViewer
          src="blob:one"
          name="one.png"
          pictures={[
            { src: 'blob:one', name: 'one.png' },
            { src: 'blob:two', name: 'two.png' },
          ]}
          onClose={() => undefined}
        />,
      ),
    );
    expect(document.querySelector('[data-slot="viewer-bar"]')?.textContent).toContain('1 of 2');
    expect(control('Previous picture').disabled).toBe(true);
    act(() => control('Next picture').click());
    expect(document.querySelector('[data-slot="viewer-bar"]')?.textContent).toContain('2 of 2');
    expect(control('Next picture').disabled).toBe(true);
  });

  it('zooms through the shared geometry and resets back to fitted', () => {
    wheelZoom(-100);
    expect(zoomPercent()).toBe(125);
    wheelZoom(100);
    expect(zoomPercent()).toBe(100);
  });

  it('keeps zoom controls off the picture, history and file actions in the footer and close last in the header', () => {
    const footer = document.querySelector('[data-slot="viewer-footer"]')!;
    const bar = document.querySelector('[data-slot="viewer-bar"]')!;
    expect(bar.lastElementChild).toBe(control('Close chart.png'));
    expect(footer.firstElementChild).toContainElement(control('Undo'));
    expect(footer.firstElementChild).toContainElement(control('Redo'));
    const share = control('Share');
    expect(footer.lastElementChild).toContainElement(share);
    for (const action of [control('Undo'), share]) {
      expect(action.closest('[data-slot="viewer-float"]')).toHaveClass('bg-panel', 'text-white');
    }
    expect(document.querySelector('[aria-label="Copy image"]')).toBeNull();
    act(() => share.click());
    expect(share).toHaveAttribute('aria-expanded', 'true');
    const menu = control('Copy image').closest('[role="menu"]');
    expect(menu).toBeVisible();
    expect(menu).toHaveTextContent('Download');
    act(() => window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape' })));
    expect(share).toHaveAttribute('aria-expanded', 'false');
    expect(menu).not.toBeInTheDocument();
    expect(document.querySelector('[aria-label="Reset zoom"]')).toBeNull();
    expect(document.querySelector('[data-slot="viewer-zoom"]')).toBeNull();
    expect(document.querySelector('input[aria-label="Zoom"]')).toBeNull();
  });

  it('edits a custom pen colour inline and remembers it after reopening', () => {
    act(() => control('Pen colour').click());
    expect(document.querySelector('input[type="color"]')).toBeNull();
    expect(document.querySelector('[aria-label="Hex colour"]')).toHaveValue('#dc2626');
    expect(document.querySelector('[aria-label="Hue"]')).toBeVisible();
    const hex = () => document.querySelector<HTMLInputElement>('input[aria-label="Hex colour"]')!;
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(hex(), '#12ab34');
      hex().dispatchEvent(new Event('input', { bubbles: true }));
    });
    expect(document.querySelector('[aria-label="Colour spectrum"]')).toBeVisible();
    expect(control('Pick colour from image')).toBeVisible();
    expect(document.querySelector('[aria-label="Apply colour"], [aria-label="Cancel colour"]')).toBeNull();
    act(() => control('Pen colour').click());
    act(() => control('Pen colour').click());
    expect(hex().value.toLowerCase()).toBe('#12ab34');
  });

  it('edits RGB and HSL channels without changing the colour on a format switch', () => {
    act(() => control('Pen colour').click());
    const field = (name: string) => document.querySelector<HTMLInputElement>(`input[aria-label="${name}"]`)!;
    const enter = (name: string, value: string) => act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(field(name), value);
      field(name).dispatchEvent(new Event('input', { bubbles: true }));
    });
    const choose = (format: string) => {
      const trigger = control('Colour format');
      expect(trigger).toHaveAttribute('role', 'combobox');
      act(() => trigger.click());
      const option = [...document.querySelectorAll<HTMLElement>('[role="option"]')].find(row => row.textContent === format)!;
      act(() => option.click());
    };
    expect(field('Hex colour')).toHaveClass('h-6');
    expect(document.querySelector('[aria-label="Image colours"]')?.textContent?.match(/HEX/g)).toHaveLength(1);
    expect(control('Colour format')).toHaveTextContent('HEX');
    enter('Hex colour', '#ff0000');
    choose('RGB');
    expect(field('Red')).toHaveClass('h-6');
    expect(field('Red')).toHaveValue('255');
    expect(field('Green').parentElement?.parentElement).toHaveTextContent('G');
    enter('Green', '254');
    act(() => field('Green').dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowUp', bubbles: true })));
    expect(field('Green')).toHaveValue('255');
    choose('HSL');
    expect(field('Hue degrees')).toHaveValue('60');
    enter('Hue degrees', '240');
    choose('HEX');
    expect(field('Hex colour')).toHaveValue('#0000ff');
  });

  it('keeps the frame, tools and action slots in place and restores zoom after cancelling crop', () => {
    const close = control('Close chart.png');
    const save = control('Save changes');
    const stage = document.querySelector('[data-slot="viewer-stage"]')!;
    const layout = stage.className;
    const tools = control('Crop');
    const footer = control('Undo').closest('[data-slot="viewer-footer"]');
    wheelZoom(-100);
    act(() => tools.click());
    const actions = stage.querySelectorAll('[aria-label="Crop options"] button');
    expect(actions[0]).toBe(control('Cancel crop'));
    expect(control('Cancel crop').nextElementSibling).toHaveAttribute('role', 'separator');
    expect(control('Apply crop').previousElementSibling).toHaveAttribute('role', 'separator');
    expect(actions[actions.length - 1]).toBe(control('Apply crop'));
    expect(close).toBeDisabled();
    expect(save).toBeDisabled();
    expect(stage.className).toBe(layout);
    expect(document.querySelector('[aria-label="Reset zoom"]')).toBeNull();
    expect(footer).toHaveAttribute('inert');
    expect(tools).toHaveAttribute('aria-pressed', 'true');
    act(() => control('Cancel crop').click());
    expect(footer).not.toHaveAttribute('inert');
    expect(zoomPercent()).toBe(125);
  });

  it('shows crop presets over the picture and resets them on cancel', () => {
    const image = document.querySelector<HTMLImageElement>('dialog[open] img')!;
    Object.defineProperties(image, { naturalWidth: { value: 400 }, naturalHeight: { value: 300 } });
    act(() => control('Crop').click());
    expect(control('Free')).toHaveAttribute('aria-checked', 'true');
    act(() => control('1:1').click());
    expect(control('1:1')).toHaveAttribute('aria-checked', 'true');
    const transforms = control('Flip vertically').parentElement!;
    expect(transforms).toHaveClass('icon-row');
    expect(transforms).not.toContainElement(control('16:9'));
    act(() => control('Flip vertically').click());
    expect(control('Flip vertically')).toHaveAttribute('aria-pressed', 'true');
    expect(control('Flip horizontally')).toHaveAttribute('aria-pressed', 'false');
    act(() => control('Flip horizontally').click());
    expect(control('Flip horizontally')).toHaveAttribute('aria-pressed', 'true');
    act(() => control('Rotate left').click());
    act(() => control('Cancel crop').click());
    expect(document.querySelector('[aria-label="Free"]')).toBeNull();
    act(() => control('Crop').click());
    expect(control('Free')).toHaveAttribute('aria-checked', 'true');
    expect(control('Flip horizontally')).toHaveAttribute('aria-pressed', 'false');
  });

  it('lets a fitted picture be cropped or cancelled without zooming', () => {
    act(() => control('Crop').click());
    for (const label of ['Cancel crop', 'Apply crop']) {
      expect(control(label).querySelector('svg')).toBeVisible();
      expect(control(label).textContent).toBe('');
    }
    expect(document.querySelector('[aria-label="Crop frame"]')).toBeVisible();
    act(() => control('Cancel crop').click());
    expect(document.querySelector('[aria-label="Crop frame"]')).toBeNull();
    expect(document.querySelector('[aria-label="Undo trim"]')).toBeNull();
  });

  it('undoes and redoes a crop with the regular history controls', async () => {
    const image = document.querySelector<HTMLImageElement>('dialog[open] img')!;
    Object.defineProperties(image, { naturalWidth: { value: 400 }, naturalHeight: { value: 300 } });
    act(() => image.dispatchEvent(new Event('load')));
    const original = image.src;
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValueOnce({ drawImage: vi.fn() } as unknown as CanvasRenderingContext2D);
    const encode = vi.spyOn(HTMLCanvasElement.prototype, 'toBlob').mockImplementation(done => done(new Blob()));
    vi.stubGlobal('URL', class extends URL {
      static createObjectURL() { return 'blob:cropped'; }
      static revokeObjectURL() {}
    });
    try {
      act(() => control('Crop').click());
      await act(async () => control('Apply crop').click());
      expect(image.src).toBe('blob:cropped');
      expect(document.querySelector('[aria-label="Undo trim"]')).toBeNull();
      expect(control('Undo')).toBeEnabled();
      act(() => control('Undo').click());
      expect(image.src).toBe(original);
      act(() => control('Redo').click());
      expect(image.src).toBe('blob:cropped');
      act(() => window.dispatchEvent(new KeyboardEvent('keydown', { key: 'z', metaKey: true })));
      expect(image.src).toBe(original);
    } finally {
      encode.mockRestore();
      vi.unstubAllGlobals();
    }
  });

  it('offers alternate shapes from the toolbar', () => {
    expect(control('Rectangle').querySelector('.rotate-45')).toBeNull();
    act(() => control('Rectangle').click());
    const shapes = control('Ellipse').closest('[data-slot="dropdown-menu-content"]');
    expect(shapes).toHaveClass('bg-menu');
    expect(shapes!.querySelectorAll('[data-slot="dropdown-menu-item"] svg')).toHaveLength(4);
    const chosen = () => document.querySelectorAll('[data-slot="dropdown-menu-item"][aria-pressed="true"]');
    expect(chosen()).toHaveLength(1);
    expect(chosen()[0]).toHaveAttribute('aria-label', 'Rectangle');
    expect(control('Ellipse')).toBeVisible();
    act(() => control('Triangle').click());
    expect(control('Triangle').getAttribute('aria-pressed')).toBe('true');
    act(() => control('Text').click());
    act(() => control('Triangle').click());
    expect(chosen()).toHaveLength(1);
    expect(chosen()[0]).toHaveAttribute('aria-label', 'Triangle');
    expect(control('Text')).toHaveAttribute('aria-pressed', 'true');
  });

  it('uses square corners and bare icons, including active tools and crop actions', () => {
    const check = () => {
      const dialog = document.querySelector('dialog[open]')!;
      const bar = dialog.querySelector('[data-slot="viewer-bar"]');
      expect(bar).toHaveClass('h-(--layout-header)');
      expect(bar?.querySelector('button[aria-label^="Close "], button[aria-label="Cancel crop"]')).toHaveClass('text-white');
      expect(bar?.closest('[class*="mix-blend-difference"]')).toBeNull();
      for (const element of dialog.querySelectorAll('[class]')) {
        expect(element.getAttribute('class')).not.toMatch(/(?:^|[ :])rounded(?!-none)(?:-| |$)/);
      }
      for (const icon of dialog.querySelectorAll('button svg')) {
        const button = icon.closest('button')!;
        expect(button.className.replace(/\S*before:\S*/g, '')).not.toMatch(/(?:^|[ :])(?:bg-(?!transparent)|p[xytrbl]?-(?!0))/);
        expect(button.className).not.toMatch(/(?:^| )size-(?!auto)/);
      }
      for (const strip of dialog.querySelectorAll('[data-slot="viewer-island"], [data-slot="viewer-bar"], [data-slot="viewer-file-actions"], [aria-label="History"]')) {
        expect(strip.className).not.toMatch(/(?:^| )(?:bg-|p[xytrbl]?-|shadow-|backdrop-)/);
      }
    };
    check();
    act(() => control('Pen').click());
    check();
    act(() => control('Crop').click());
    check();
  });

  it('keeps drawing tools in one floating strip and reveals one panel at a time', () => {
    const strip = document.querySelector('[data-slot="viewer-island"]');
    for (const tool of ['Move', 'Pen', 'Text', 'Rectangle', 'Eraser', 'Crop', 'Pen colour']) {
      expect(strip).toContainElement(control(tool));
      expect(control(tool)).toBeVisible();
    }
    const save = control('Save changes');
    expect(strip?.closest('[data-slot="viewer-bar"]')).not.toContainElement(save);
    const actions = control('Share').closest('[data-slot="viewer-file-actions"]')!;
    expect(actions.lastElementChild).toBe(save);
    expect(save.previousElementSibling).toHaveAttribute('role', 'separator');
    expect(control('Share').querySelector('svg')).toHaveClass('size-(--icon-action)');
    expect(control('Save changes').querySelector('svg')).toBeVisible();
    expect(control('Save changes').textContent).toBe('');
    expect(strip?.parentElement).toHaveClass('left-1/2', '-translate-x-1/2');

    expect(strip?.className).not.toContain('mix-blend');
    for (const name of ['Move', 'Pen', 'Text', 'Rectangle', 'Eraser', 'Crop']) {
      expect(control(name)).toHaveClass('text-white');
    }
    expect(control('Move')).toHaveClass('aria-pressed:text-accent-ink');
    expect(control('Move').getAttribute('aria-pressed')).toBe('true');
    expect(control('Save changes')).toBeVisible();
    expect(control('Share')).toBeVisible();
    expect(document.querySelector('[aria-label="White pen"]')).toBeNull();
    act(() => control('Pen colour').click());
    const colours = document.querySelector('[aria-label="Image colours"]');
    expect(colours).not.toHaveTextContent('Colour');
    expect(control('Pen colour').querySelector('svg')).toBeNull();
    expect(colours?.querySelector('[aria-label="Custom colour"]')).toBeNull();
    expect(colours?.querySelector('[aria-label="Colour spectrum"]')).toBeVisible();
    expect(colours?.querySelector('[aria-label="Pen colours"]')).toBeNull();
    act(() => control('Pen colour').click());
    expect(document.querySelector('[aria-label="Colour spectrum"]')).toBeNull();
    expect(document.querySelector('input[aria-label="Stroke width"]')).toBeNull();
    expect(document.querySelector('[aria-label="Reset zoom"]')).toBeNull();
    expect(control('Undo')).toBeVisible();
  });

  // The footer has no text line: entering drawing mode leaves its hidden
  // announcement empty, and Apply appears only where there is somewhere to apply it.
  it('keeps the footer free of text, and only offers Apply when there is somewhere to apply it', () => {
    expect(document.querySelector('dialog[open] .border-t [aria-live]')).toBeNull();
    expect(document.querySelector('[aria-live="polite"]')?.textContent).toBe('');
    act(() => control('Pen').click());
    expect(document.querySelector('[aria-live="polite"]')?.textContent).toBe('');

    act(() =>
      root.render(
        <ImageViewer
          src="blob:picture"
          name="chart.png"
          onClose={() => undefined}
          onApply={() => undefined}
          applyLabel="Attach to message"
        />,
      ),
    );
    expect(named('Attach to message')).toBeVisible();
  });

  // Regression, user report: copying left a confirmation sentence below the toolbar
  // until the viewer closed. Keep its announcement, but not a visible footer line.
  it('copies the picture without displaying a footer confirmation', async () => {
    const native = vi.spyOn(Capacitor, 'isNativePlatform').mockReturnValue(false);
    const write = vi.fn().mockResolvedValue(undefined);
    vi.stubGlobal('navigator', { ...navigator, clipboard: { write } });
    vi.stubGlobal(
      'ClipboardItem',
      class {
        constructor(items: Record<string, Blob>) {
          Object.assign(this, items);
        }
      },
    );
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValue({
      drawImage: vi.fn(),
    } as unknown as CanvasRenderingContext2D);
    const blob = new Blob(['image'], { type: 'image/png' });
    const toBlob = vi
      .spyOn(HTMLCanvasElement.prototype, 'toBlob')
      .mockImplementation((callback) => callback(blob));
    const picture = document.querySelector<HTMLImageElement>('dialog[open] img');
    if (!picture) throw new Error('no picture in the viewer');
    Object.defineProperties(picture, {
      naturalWidth: { configurable: true, value: 4 },
      naturalHeight: { configurable: true, value: 4 },
    });

    try {
      act(() => control('Share').click());
      await act(async () => control('Copy image').click());
      expect(control('Share')).toHaveAttribute('aria-expanded', 'false');
      expect(write).toHaveBeenCalledOnce();
      const announcement = document.querySelector<HTMLElement>('[aria-live="polite"]');
      expect(announcement?.textContent).toBe('Image copied. Paste it into your next message.');
      expect(document.querySelector('dialog[open] .border-t [aria-live]')).toBeNull();
      expect(document.querySelector('[role="alert"]')).toBeNull();
    } finally {
      native.mockRestore();
      toBlob.mockRestore();
      vi.unstubAllGlobals();
    }
  });
});

// Regression, user report: pressing Save on an untouched shared picture started a
// full-resolution PNG encode. On a phone photo WebKit could hang on it with the whole
// app unresponsive even though there were no edited pixels to keep. The stubbed canvas
// makes any encode fail loudly, so an empty status line is the proof none was started.
it('closes an untouched pending image without preparing a replacement', async () => {
  const applied = vi.fn();
  const closed = vi.fn();
  act(() =>
    root.render(
      <ImageViewer
        src="blob:shared-photo"
        name="shared-photo.jpg"
        onClose={closed}
        onApply={applied}
      />,
    ),
  );

  act(() => control('Pen').click());
  await act(async () => control('Save changes').click());

  expect(applied).not.toHaveBeenCalled();
  expect(closed).toHaveBeenCalledOnce();
  expect(document.querySelector('[aria-live="polite"]')?.textContent).toBe('');
});

// Regression, user report: in Safari's full screen window, Escape closed the viewer and
// also left full screen. Safari leaves full screen on every Escape the page does not claim.
it('claims the Escape that closes it', () => {
  const closed = vi.fn();
  act(() => root.render(<ImageViewer src="blob:picture" name="chart.png" onClose={closed} />));

  const escape = new KeyboardEvent('keydown', { key: 'Escape', cancelable: true });
  act(() => {
    window.dispatchEvent(escape);
  });

  expect(closed).toHaveBeenCalledOnce();
  expect(escape.defaultPrevented).toBe(true);
});
// Regression: the CSS transition meant for button/reset snaps also applied
// while a finger was dragging the picture every frame, fighting the direct
// pointer-driven transform and reading as pinch/pan stutter and lag.
it('suspends the snap transition while a pinch or pan is live, and restores it on lift', () => {
  const surface = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
  const transformed = document.querySelector<HTMLDivElement>('.origin-center');
  if (!surface || !transformed) throw new Error('viewer surface not found');
  Element.prototype.setPointerCapture = vi.fn();

  expect(transformed.style.transitionDuration).toBe('');

  act(() => {
    surface.dispatchEvent(
      new PointerEvent('pointerdown', {
        pointerId: 1,
        clientX: 0,
        clientY: 0,
        bubbles: true,
      }),
    );
  });
  expect(transformed.style.transitionDuration).toBe('0ms');

  act(() => {
    surface.dispatchEvent(
      new PointerEvent('pointermove', {
        pointerId: 1,
        clientX: 10,
        clientY: 0,
        bubbles: true,
      }),
    );
  });
  expect(transformed.style.transitionDuration).toBe('0ms');

  act(() => {
    surface.dispatchEvent(
      new PointerEvent('pointerup', {
        pointerId: 1,
        clientX: 10,
        clientY: 0,
        bubbles: true,
      }),
    );
  });
  expect(transformed.style.transitionDuration).toBe('');
});

// Regression, iOS draw pinch: the canvas drew the primary finger but stopped it
// before the viewport's bubble handler registered the first point. The second
// finger then looked like the only pointer, so pinch-to-zoom could not start.
// The viewport must record its pointers in capture phase while the annotation
// layer lets the second finger reach its move handler.
it('still pinch-zooms with a second finger while a stroke is in progress', () => {
  Element.prototype.setPointerCapture = vi.fn();
  wheelZoom(-100);
  act(() => control('Pen').click());
  const stage = document.querySelector<HTMLElement>('dialog[open] .transform-gpu');
  expect(stage?.style.transform).toMatch(/scale\(1\.25\)$/);

  const canvas = document.querySelector('canvas');
  if (!canvas) throw new Error('annotation canvas not found');

  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointerdown', {
        pointerId: 1,
        isPrimary: true,
        clientX: 0,
        clientY: 0,
        bubbles: true,
      }),
    );
  });
  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointerdown', {
        pointerId: 2,
        isPrimary: false,
        clientX: 300,
        clientY: 0,
        bubbles: true,
      }),
    );
  });
  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointermove', {
        pointerId: 2,
        isPrimary: false,
        clientX: 250,
        clientY: 0,
        bubbles: true,
      }),
    );
  });

  expect(stage?.style.transform).not.toMatch(/scale\(1\.25\)$/);
});

// Regression, reported on mobile: pinching to zoom while the pen was out kept
// the first finger's stroke alive, so every two-finger zoom scribbled a line
// across the picture. A second finger means pinch — the mark is abandoned.
it('abandons the stroke in progress when a second finger starts a pinch', () => {
  Element.prototype.setPointerCapture = vi.fn();
  act(() => control('Pen').click());
  const canvas = document.querySelector('canvas');
  if (!canvas) throw new Error('annotation canvas not found');
  canvas.width = 400;
  canvas.height = 300;
  canvas.getBoundingClientRect = () => ({ left: 0, top: 0, width: 400, height: 300 }) as DOMRect;

  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointerdown', {
        pointerId: 1,
        isPrimary: true,
        clientX: 10,
        clientY: 10,
        bubbles: true,
      }),
    );
  });
  expect(named('Undo').disabled).toBe(false);

  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointerdown', {
        pointerId: 2,
        isPrimary: false,
        clientX: 300,
        clientY: 10,
        bubbles: true,
      }),
    );
  });
  expect(named('Undo').disabled).toBe(true);

  // The finger that is now half of the pinch must not keep painting either.
  act(() => {
    canvas.dispatchEvent(
      new PointerEvent('pointermove', {
        pointerId: 1,
        isPrimary: true,
        clientX: 80,
        clientY: 60,
        bubbles: true,
      }),
    );
  });
  expect(named('Undo').disabled).toBe(true);
});

// Regression, reported from the app: a stroke only appeared when the finger
// touched down exactly on the picture's edge. Starting on the dark margin a
// little outside it and dragging in drew nothing at all, even well past the
// point where ink should have appeared.
it('draws a stroke that starts beside the picture and crosses onto it', () => {
  Element.prototype.setPointerCapture = vi.fn();
  act(() => control('Pen').click());
  const viewport = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
  const canvas = document.querySelector('canvas');
  if (!viewport || !canvas) throw new Error('viewer surface not found');
  canvas.width = 400;
  canvas.height = 300;
  canvas.getBoundingClientRect = () =>
    ({ left: 100, top: 100, width: 400, height: 300 }) as DOMRect;

  const at = (type: string, x: number, y: number) =>
    act(() => {
      viewport.dispatchEvent(
        new PointerEvent(type, {
          pointerId: 1,
          isPrimary: true,
          clientX: x,
          clientY: y,
          bubbles: true,
        }),
      );
    });

  // Down on the margin, left of the picture, then in.
  at('pointerdown', 40, 200);
  at('pointermove', 160, 200);
  at('pointerup', 160, 200);

  expect(named('Undo').disabled).toBe(false);
});

// Regression, user report (paraphrased: "in the edit mode I cannot move the picture;
// a drag on the area beside it does nothing"). With the pen out, a mouse had no way
// to move the picture: every drag was a stroke and the wheel was ignored. A finger
// has a second finger for that, a mouse has the margin and the wheel.
describe('a mouse while the pen is out', () => {
  const surface = () => {
    const viewport = document.querySelector<HTMLDivElement>('[data-slot="viewer-stage"]');
    const stage = document.querySelector<HTMLDivElement>('dialog[open] .transform-gpu');
    if (!viewport || !stage) throw new Error('viewer surface not found');
    // The picture is at 100..500 x 100..400; all around it is margin.
    stage.getBoundingClientRect = () =>
      ({ left: 100, top: 100, right: 500, bottom: 400, width: 400, height: 300 }) as DOMRect;
    return { viewport, stage };
  };
  const mouse = (target: Element, type: string, x: number, y: number) =>
    act(() => {
      target.dispatchEvent(
        new PointerEvent(type, {
          pointerId: 1,
          isPrimary: true,
          pointerType: 'mouse',
          clientX: x,
          clientY: y,
          bubbles: true,
        }),
      );
    });

  it('moves the picture with a drag on the margin, and draws nothing', () => {
    Element.prototype.setPointerCapture = vi.fn();
    act(() => control('Pen').click());
    const { viewport, stage } = surface();

    mouse(viewport, 'pointerdown', 40, 200);
    mouse(viewport, 'pointermove', 90, 260);
    mouse(viewport, 'pointerup', 90, 260);

    expect(stage.style.transform).toMatch(/^translate3d\(50px, 60px, 0(?:px)?\) scale\(1\)$/);
    expect(named('Undo').disabled).toBe(true);
  });

  it('dismisses the colour panel without drawing under the tap', () => {
    Element.prototype.setPointerCapture = vi.fn();
    const { stage } = surface();
    const canvas = document.querySelector('canvas')!;
    canvas.getBoundingClientRect = stage.getBoundingClientRect;
    act(() => control('Pen').click());
    act(() => control('Pen colour').click());
    const tap = () => {
      mouse(canvas, 'pointerdown', 200, 200);
      mouse(canvas, 'pointerup', 200, 200);
    };
    tap();
    expect(document.querySelector('[aria-label="Colour spectrum"]')).toBeNull();
    expect(control('Undo').disabled).toBe(true);
    tap();
    expect(control('Undo').disabled).toBe(false);
  });

  function drawStroke() {
    Element.prototype.setPointerCapture = vi.fn();
    act(() => control('Pen').click());
    const { viewport, stage } = surface();
    const canvas = document.querySelector('canvas');
    if (!canvas) throw new Error('annotation canvas not found');
    canvas.width = 400;
    canvas.height = 300;
    canvas.getBoundingClientRect = stage.getBoundingClientRect;

    mouse(viewport, 'pointerdown', 200, 200);
    mouse(viewport, 'pointermove', 260, 240);
    mouse(viewport, 'pointerup', 260, 240);

    return stage;
  }

  function selectMark() {
    act(() => control('Move').click());
    const { viewport } = surface();
    mouse(viewport, 'pointerdown', 230, 220);
    mouse(viewport, 'pointerup', 230, 220);
  }

  it('uses the viewer close button to cancel redraw before closing the picture', () => {
    const close = vi.fn();
    act(() => root.render(<ImageViewer src="blob:picture" name="chart.png" onApply={() => undefined} onClose={close} />));
    drawStroke();
    selectMark();
    const button = control('Close chart.png');
    act(() => control('Redraw stroke').click());
    expect(control('Cancel redraw')).toBe(button);
    expect(document.body).not.toHaveTextContent('Draw to replace stroke');
    act(() => button.click());
    expect(close).not.toHaveBeenCalled();
    expect(control('Redraw stroke')).toBeVisible();
    expect(control('Close chart.png')).toBe(button);
    act(() => button.click());
    expect(close).toHaveBeenCalledOnce();
  });

  function blueInk() {
    const input = document.querySelector<HTMLInputElement>('[aria-label="Hex colour"]')!;
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(input, '#3b5ff0');
      input.dispatchEvent(new Event('input', { bubbles: true }));
    });
    act(() => control('Pen colour').click());
  }

  it('redraws a selected stroke in its own colour and undoes the replacement in one step', () => {
    drawStroke();
    selectMark();
    act(() => control('Pen colour').click());
    blueInk();
    expect(control('Redraw stroke')).toBeVisible();
    act(() => control('Redraw stroke').click());
    act(() => control('Cancel redraw').click());
    act(() => control('Redraw stroke').click());
    const { viewport } = surface();
    mouse(viewport, 'pointerdown', 320, 300);
    mouse(viewport, 'pointermove', 380, 300);
    mouse(viewport, 'pointerup', 380, 300);
    selectMark();
    expect(document.querySelector('[aria-label="Redraw stroke"]')).toBeNull();
    mouse(viewport, 'pointerdown', 350, 300);
    mouse(viewport, 'pointerup', 350, 300);
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
    act(() => control('Undo').click());
    selectMark();
    expect(control('Redraw stroke')).toBeVisible();
  });

  it('waits for the sampling click before putting Delete back under the pointer', () => {
    const stage = drawStroke();
    selectMark();
    act(() => control('Pen colour').click());
    act(() => control('Pick colour from image').click());
    const image = document.querySelector<HTMLImageElement>('dialog[open] img')!;
    image.getBoundingClientRect = stage.getBoundingClientRect;
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValueOnce({
      drawImage: vi.fn(),
      getImageData: () => ({ data: new Uint8ClampedArray([59, 95, 240, 255]) }),
    } as unknown as CanvasRenderingContext2D);
    mouse(image, 'pointerdown', 210, 230);
    mouse(image, 'pointerup', 210, 230);
    expect(document.querySelector('[aria-label="Delete selection"]')).toBeNull();
    act(() => image.dispatchEvent(new MouseEvent('click', { bubbles: true, clientX: 210, clientY: 230 })));
    expect(document.querySelector('[aria-label="Delete selection"]')).toBeNull();
    act(() => control('Pen colour').click());
    expect(control('Delete selection')).toBeVisible();
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
  });

  it.each([
    [238, 'rgb(0, 0, 0)'],
    [24, 'rgb(255, 255, 255)'],
  ] as const)('contrasts text with the image at brightness %s and keeps the caret in the draft', (shade, expected) => {
    Element.prototype.setPointerCapture = vi.fn();
    const { viewport, stage } = surface();
    const canvas = document.querySelector('canvas')!;
    canvas.getBoundingClientRect = stage.getBoundingClientRect;
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValueOnce({
      drawImage: vi.fn(),
      getImageData: () => ({ data: new Uint8ClampedArray([shade, shade, shade, 255]) }),
    } as unknown as CanvasRenderingContext2D);
    act(() => control('Text').click());
    mouse(viewport, 'pointerdown', 210, 230);
    mouse(viewport, 'pointerup', 210, 230);
    const field = document.querySelector('textarea')!;
    expect(field).toHaveFocus();
    expect(field.style.color).toBe(expected);
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')!.set!.call(field, 'Test');
      field.dispatchEvent(new Event('input', { bubbles: true }));
    });
    mouse(field, 'pointerdown', 225, 230);
    expect(field).toHaveValue('Test');
    expect(control('Undo')).toBeDisabled();
  });

  it.each(['Move', 'Text'])('sizes and edits a label through its menu with %s', async (tool) => {
    Element.prototype.setPointerCapture = vi.fn();
    const { viewport, stage } = surface();
    document.querySelector('canvas')!.getBoundingClientRect = stage.getBoundingClientRect;
    act(() => control('Text').click());
    mouse(viewport, 'pointerdown', 210, 230);
    mouse(viewport, 'pointerup', 210, 230);
    const field = document.querySelector('textarea')!;
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')!.set!.call(field, 'Original');
      field.dispatchEvent(new Event('input', { bubbles: true }));
      field.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
    });
    if (tool === 'Move') act(() => control('Move').click());
    for (const type of ['pointerdown', 'pointerup']) {
      act(() => {
        viewport.dispatchEvent(new PointerEvent(type, {
          pointerId: 3, pointerType: 'touch', clientX: 215, clientY: 232, bubbles: true,
        }));
      });
    }
    const actions = control('Edit text').parentElement!;
    expect(actions).toContainElement(control('Edit text'));
    expect(control('Edit text').querySelector('svg')).toHaveClass('lucide-text-cursor');
    Object.defineProperties(actions, { offsetWidth: { value: 76 }, offsetHeight: { value: 36 } });
    const box = document.querySelector<HTMLElement>('[data-slot="selection-box"]')!;
    actions.parentElement!.getBoundingClientRect = () => new DOMRect(0, 0, 1024, 768);
    box.getBoundingClientRect = () => new DOMRect(410, 230, parseFloat(box.style.width) * 3, 24);
    await act(async () => { stage.dataset.layout = 'center'; });
    expect(parseFloat(actions.style.left) + actions.offsetWidth).toBeCloseTo(box.getBoundingClientRect().right);
    expect(parseFloat(actions.style.top)).toBeCloseTo(box.getBoundingClientRect().top - 48);
    const originalWidth = box.style.width;
    expect(document.querySelector('input[aria-label="Stroke width"]')).toBeNull();
    const range = document.querySelector<HTMLInputElement>('input[aria-label="Font size"]')!;
    expect(range).toBeVisible();
    await act(async () => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(range, '36');
      range.dispatchEvent(new Event('input', { bubbles: true }));
    });
    expect(range).toHaveAttribute('aria-valuetext', '36px');
    expect(range.closest('[data-slot="viewer-size"]')?.querySelector('svg')).toHaveClass('lucide-type');
    expect(box.style.width).not.toBe(originalWidth);
    expect(parseFloat(actions.style.left) + actions.offsetWidth).toBeCloseTo(box.getBoundingClientRect().right);
    actions.parentElement!.getBoundingClientRect = () => new DOMRect(0, 0, 320, 667);
    box.getBoundingClientRect = () => new DOMRect(140, 80, 180, 52);
    await act(async () => { stage.dataset.layout = 'narrow'; });
    expect(parseFloat(actions.style.top)).toBe(144);
    expect(parseFloat(actions.style.left) + actions.offsetWidth).toBeLessThanOrEqual(320 - 64);
    const style = document.documentElement.style;
    style.setProperty('--annotation-family', 'monospace');
    style.setProperty('--annotation-weight', '400');
    try {
      act(() => control('Edit text').click());
    } finally {
      style.removeProperty('--annotation-family');
      style.removeProperty('--annotation-weight');
    }
    expect(document.querySelector('textarea')).toHaveValue('Original');
    expect(document.querySelector('textarea')).toHaveFocus();
    expect(document.querySelector('textarea')?.style.fontSize).toBe('36px');
    expect(zoomPercent()).toBe(100);
  });

  it('uses only the header colour picker for a selected mark', () => {
    drawStroke();
    selectMark();
    expect(document.querySelector('[aria-label="Selection colour"]')).toBeNull();
    act(() => control('Pen colour').click());
    expect(document.querySelectorAll('[aria-label="Colour spectrum"]')).toHaveLength(1);
    expect(document.querySelector('[aria-label="Image colours"]')).toContainElement(control('Pick colour from image'));
    expect(control('Colour format')).toBeVisible();
    blueInk();
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
  });

  it('shows stroke width only while a drawn mark is selected', () => {
    const width = () => document.querySelector<HTMLInputElement>('input[aria-label="Stroke width"]');
    drawStroke();
    expect(width()).toBeNull();
    selectMark();
    expect(width()).toBeVisible();
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(width(), '2.2');
      width()!.dispatchEvent(new Event('input', { bubbles: true }));
    });
    act(() => control('Pen').click());
    expect(width()).toBeNull();
    selectMark();
    expect(width()).toHaveAttribute('aria-valuetext', '2.2×');
  });

  it('changes only the selected mark and groups a width drag into one undo step', () => {
    drawStroke();
    selectMark();
    const trigger = control('Pen colour');
    expect(control('Text').querySelector('svg')).toHaveClass('lucide-letter-a');
    expect(control('Pen').querySelector('svg')).toHaveClass('lucide-pen-line');
    expect(control('Redraw stroke').querySelector('svg')).toHaveClass('lucide-pen-tool');
    expect(trigger).toHaveAttribute('aria-expanded', 'false');
    expect([...control('Redraw stroke').parentElement!.querySelectorAll('button')]).toEqual([
      control('Redraw stroke'), control('Delete selection'),
    ]);
    expect(document.querySelector('[aria-label="Selection actions"]')).toBeNull();
    act(() => trigger.click());
    expect(trigger).toHaveAttribute('aria-expanded', 'true');
    const tools = document.querySelector('[aria-label="Image colours"]');
    expect(tools).toBeVisible();
    expect(document.querySelector('[aria-label="Selection tools"]')).toBeNull();
    expect(tools).toHaveClass('overflow-clip');
    expect(tools!.querySelector('[data-slot="dropdown-menu-separator"]')).toBeNull();
    for (const icon of [trigger, tools!].flatMap((element) => [...element.querySelectorAll('svg')])) {
      expect(icon).toHaveAttribute('fill', 'none');
    }
    const width = () => document.querySelector<HTMLInputElement>('input[aria-label="Stroke width"]')!;
    expect(tools).toContainElement(control('Pick colour from image'));
    blueInk();
    expect(control('Delete selection')).toHaveClass('text-err-ink');
    const range = width();
    expect(document.querySelector('[data-slot="viewer-footer"]')).not.toContainElement(range);
    expect(range).toHaveAttribute('aria-orientation', 'vertical');
    expect(range.closest('[data-slot="viewer-size"]')).toHaveClass('right-2');
    expect(document.querySelectorAll('input[aria-label="Stroke width"]')).toHaveLength(1);
    expect(range).toBeVisible();
    expect(trigger).toHaveAttribute('aria-expanded', 'false');
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
    expect(control('Delete selection')).toBeVisible();
    expect(range).toBeVisible();
    expect(control('Pen colour')).toHaveAttribute('aria-expanded', 'false');
    expect(document.querySelector('[aria-label="Reset zoom"]')).toBeNull();
    act(() => {
      range.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }));
      for (const width of ['1.5', '2']) {
        Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(range, width);
        range.dispatchEvent(new Event('input', { bubbles: true }));
      }
      range.dispatchEvent(new PointerEvent('pointerup', { bubbles: true }));
    });
    expect(control('Delete selection')).toBeVisible();
    expect(range.value).toBe('2');
    act(() => control('Pen').click());
    expect(width()).toBeNull();
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#dc2626' });
    selectMark();
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
    expect(width().value).toBe('2');
    act(() => control('Undo').click());
    selectMark();
    expect(width().value).toBe('1');
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#3b5ff0' });
    act(() => control('Undo').click());
    selectMark();
    expect(control('Pen colour').firstElementChild).toHaveStyle({ backgroundColor: '#dc2626' });
  });

  it.each(['button', 'Backspace'])('deletes a selection with %s and restores it with Undo', (key) => {
    drawStroke();
    selectMark();
    expect(control('Redraw stroke')).toBeVisible();
    expect(control('Redraw stroke').closest('[data-slot="viewer-island"]')).toBeNull();
    if (key === 'button') {
      act(() => control('Delete selection').click());
    } else act(() => window.dispatchEvent(new KeyboardEvent('keydown', { key })));
    expect(document.querySelector('[aria-label="Selected annotation"]')).toBeNull();
    selectMark();
    expect(document.querySelector('[aria-label="Redraw stroke"]')).toBeNull();
    act(() => control('Undo').click());
    selectMark();
    expect(control('Redraw stroke')).toBeVisible();
  });

  it('selects and moves a mark without panning and can undo the move', () => {
    const stage = drawStroke();
    const { viewport } = surface();
    act(() => control('Move').click());
    const before = stage.style.transform;
    mouse(viewport, 'pointerdown', 200, 200);
    mouse(viewport, 'pointermove', 220, 210);
    mouse(viewport, 'pointerup', 220, 210);
    expect(document.querySelector('[aria-label="Selected annotation"]')).toBeVisible();
    expect(stage.style.transform).toBe(before);
    act(() => control('Undo').click());
    expect(control('Undo').disabled).toBe(false);
  });

  it('attaches the edited gallery picture to the next message', async () => {
    const attach = vi.fn().mockResolvedValue(undefined);
    const close = vi.fn();
    act(() =>
      root.render(
        <AttachImageContext.Provider value={attach}>
          <ImageViewer
            src="blob:one"
            name="one.png"
            pictures={[
              { src: 'blob:one', name: 'one.png' },
              { src: 'blob:two', name: 'two.jpg' },
            ]}
            onClose={close}
          />
        </AttachImageContext.Provider>,
      ),
    );
    act(() => control('Next picture').click());
    drawStroke();
    const image = document.querySelector('dialog[open] img');
    expect(image).toHaveAttribute('src', 'blob:two');
    Object.defineProperties(image, { naturalWidth: { value: 400 }, naturalHeight: { value: 300 } });
    const drawImage = vi.fn();
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValue({ drawImage } as unknown as CanvasRenderingContext2D);
    const blob = new Blob(['edited'], { type: 'image/png' });
    const encode = vi.spyOn(HTMLCanvasElement.prototype, 'toBlob').mockImplementation((done) => done(blob));
    try {
      await act(async () => control('Attach to message').click());
      expect(drawImage).toHaveBeenCalledTimes(2);
      expect(attach).toHaveBeenCalledWith(blob, 'two.png');
      expect(close).toHaveBeenCalledOnce();
    } finally {
      encode.mockRestore();
    }
  });

  it.each(['ctrlKey', 'metaKey'])('uses %s for drawing history without passing it to the composer', (modifier) => {
    drawStroke();
    const shortcut = (key: string, shiftKey = false) => {
      const event = new KeyboardEvent('keydown', { key, [modifier]: true, shiftKey, bubbles: true, cancelable: true });
      act(() => { window.dispatchEvent(event); });
      expect(event.defaultPrevented).toBe(true);
    };
    shortcut('z');
    expect(named('Undo').disabled).toBe(true);
    shortcut('Z', true);
    expect(named('Undo').disabled).toBe(false);
    shortcut('z');
    if (modifier === 'ctrlKey') shortcut('y');
    else act(() => named('Redo').click());
    expect(named('Undo').disabled).toBe(false);
  });

  // The view a person chose is the place they want to draw.
  it('keeps the zoom when the pen comes out', () => {
    wheelZoom(-100);
    act(() => control('Pen').click());
    expect(surface().stage.style.transform).toMatch(/scale\(1\.25\)$/);
  });

  // Move is the hand that moves the picture: a drag on it pans and draws nothing.
  it('pans with a drag on the picture when Move is chosen', () => {
    Element.prototype.setPointerCapture = vi.fn();
    act(() => control('Pen').click());
    act(() => control('Move').click());
    const { viewport, stage } = surface();
    mouse(viewport, 'pointerdown', 200, 200);
    mouse(viewport, 'pointermove', 230, 210);
    mouse(viewport, 'pointerup', 230, 210);
    expect(stage.style.transform).toMatch(/^translate3d\(30px, 10px, 0(?:px)?\) scale\(1\)$/);
    expect(named('Undo').disabled).toBe(true);
  });
});

// Regression, user report ("on desktop and safari the zooming is too fast and not
// reliable when it comes to artefacts and the images"): the wheel was handled through
// React's `onWheel`, which React attaches PASSIVE at the root, so the
// `preventDefault()` in it was ignored and the browser kept its own page zoom under
// the open picture. Every event also moved the picture a fixed 15%, so one flick of a
// trackpad — sixty events a second — hit the 6x ceiling instantly.
it('takes the wheel itself, and moves by the distance scrolled', () => {
  const surface = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
  if (!surface) throw new Error('viewer surface not found');

  const notch = new WheelEvent('wheel', {
    deltaY: -100,
    bubbles: true,
    cancelable: true,
  });
  act(() => {
    surface.dispatchEvent(notch);
  });
  expect(notch.defaultPrevented).toBe(true);
  expect(zoomPercent()).toBe(125);

  wheelZoom(100);
  // Ten frames of a trackpad glide are still less than one notch.
  act(() => {
    for (let i = 0; i < 10; i += 1) {
      surface.dispatchEvent(
        new WheelEvent('wheel', {
          deltaY: -2,
          bubbles: true,
          cancelable: true,
        }),
      );
    }
  });
  const glided = zoomPercent();
  expect(glided).toBeGreaterThan(100);
  expect(glided).toBeLessThan(125);
});

// Safari sends `gesturestart`/`gesturechange`/`gestureend` for a trackpad pinch
// INSTEAD of the ctrl+wheel every other browser sends, so on Safari the viewer's own
// pinch never ran and the page zoomed instead.
it("zooms with Safari's own trackpad pinch", () => {
  const surface = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
  if (!surface) throw new Error('viewer surface not found');

  const gesture = (type: string, scale: number) =>
    Object.assign(new Event(type, { bubbles: true, cancelable: true }), {
      scale,
      clientX: 0,
      clientY: 0,
    });

  const start = gesture('gesturestart', 1);
  act(() => {
    surface.dispatchEvent(start);
  });
  expect(start.defaultPrevented).toBe(true);

  act(() => {
    surface.dispatchEvent(gesture('gesturechange', 2));
  });
  expect(zoomPercent()).toBe(200);

  act(() => {
    surface.dispatchEvent(gesture('gestureend', 2));
  });
  expect(zoomPercent()).toBe(200);
});

// A phone sends no double click for a double tap on a surface that keeps every touch,
// so the viewer reads the two taps itself — the same way a PDF page does.
it('zooms in and back out with a double tap of a finger', () => {
  const surface = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
  if (!surface) throw new Error('viewer surface not found');
  Element.prototype.setPointerCapture = vi.fn();
  const tap = () => {
    for (const type of ['pointerdown', 'pointerup']) {
      act(() => {
        surface.dispatchEvent(
          new PointerEvent(type, {
            pointerId: 3,
            pointerType: 'touch',
            clientX: 0,
            clientY: 0,
            bubbles: true,
          }),
        );
      });
    }
  };

  tap();
  expect(zoomPercent()).toBe(100);
  tap();
  expect(zoomPercent()).toBe(200);
  tap();
  tap();
  expect(zoomPercent()).toBe(100);
});

// Regression, user report ("when I click the image I cannot jump to the next
// one with the arrows left/right"): a gallery opened one picture at a time —
// the viewer showed only what was tapped and the arrow keys did nothing, so
// reading a contact sheet cost one close-and-tap per image.
describe('a gallery in the viewer', () => {
  const pictures = [
    { src: 'blob:one', name: 'one.png' },
    { src: 'blob:two', name: 'two.png' },
    { src: 'blob:three', name: 'three.png' },
  ];

  const open = (at: number, shown = pictures) =>
    act(() =>
      root.render(
        <ImageViewer
          src={shown[at].src}
          name={shown[at].name}
          pictures={shown}
          at={at}
          onClose={() => undefined}
        />,
      ),
    );

  const title = () => document.querySelector('dialog[open] h2')?.textContent;
  const shownSrc = () => document.querySelector('dialog[open] img')?.getAttribute('src');
  const press = (key: string) =>
    act(() => {
      window.dispatchEvent(new KeyboardEvent('keydown', { key }));
    });
  const stage = () => document.querySelector<HTMLElement>('dialog[open] .transform-gpu');
  const finger = (type: string, x: number, y = 300) => {
    const glass = document.querySelector<HTMLDivElement>('dialog[open] .cursor-grab');
    if (!glass) throw new Error('viewer surface not found');
    act(() => {
      glass.dispatchEvent(
        new PointerEvent(type, {
          pointerId: 7,
          isPrimary: true,
          clientX: x,
          clientY: y,
          bubbles: true,
        }),
      );
    });
  };
  // A finger down at 200 and lifted at `to`: left of it is the next picture.
  const swipe = (to: number) => {
    Element.prototype.setPointerCapture = vi.fn();
    finger('pointerdown', 200);
    finger('pointermove', to);
    finger('pointerup', to);
  };

  it('walks to the next and previous picture with the arrow keys', () => {
    open(1);
    expect(title()).toBe('two.png');

    press('ArrowRight');
    expect(title()).toBe('three.png');
    expect(shownSrc()).toBe('blob:three');

    press('ArrowLeft');
    press('ArrowLeft');
    expect(title()).toBe('one.png');
    expect(shownSrc()).toBe('blob:one');
  });

  // Regression, user report ("in the application we should not have the left right
  // … on iOS and android we should have swipes working"): the gallery was walked
  // only from a pair of chevrons on the toolbar, and dragging the picture — the one
  // gesture a phone offers — did nothing at all.
  it('walks the gallery with a swipe, and keeps no arrows to press instead', () => {
    open(0);
    expect(document.querySelector('[aria-label="Next image"]')).toBeNull();
    expect(document.querySelector('[aria-label="Previous image"]')).toBeNull();

    swipe(60);
    expect(title()).toBe('two.png');
    expect(shownSrc()).toBe('blob:two');
    swipe(340);
    expect(title()).toBe('one.png');
  });

  // A gesture that moves nothing until it fires reads as a dead screen, so the
  // picture travels with the finger — and comes back when the drag stops short.
  it('carries the picture with the finger, and puts it back if it stopped short', () => {
    open(1);
    Element.prototype.setPointerCapture = vi.fn();
    finger('pointerdown', 200);
    finger('pointermove', 170);
    expect(stage()?.style.transform).toMatch(/translate3d\(-30px, 0(?:px)?, 0(?:px)?\)/);

    finger('pointerup', 170);
    expect(stage()?.style.transform).not.toContain('-30px');
    expect(title()).toBe('two.png');
  });

  // Regression, user report (paraphrased: "to move the picture I must zoom in a
  // lot; a drag on the dark area beside it does not move it"). A zoomed-out
  // picture is moved, and only a fitted one walks the gallery.
  it('drags a zoomed-out picture from the margin instead of swiping', () => {
    open(1);
    wheelZoom(100);
    Element.prototype.setPointerCapture = vi.fn();
    finger('pointerdown', 200);
    finger('pointermove', 60, 360);
    finger('pointerup', 60, 360);
    expect(stage()?.style.transform).toMatch(/translate3d\(-140px, 60px, 0(?:px)?\)/);
    expect(title()).toBe('two.png');
  });

  // A pointer the SYSTEM takes away — a call, a notification, the edge gesture —
  // is not a reader asking for the next picture.
  it('keeps the picture it was on when the touch is cancelled', () => {
    open(0);
    Element.prototype.setPointerCapture = vi.fn();
    finger('pointerdown', 200);
    finger('pointermove', 40);
    finger('pointercancel', 40);
    expect(title()).toBe('one.png');
    expect(stage()?.style.transform).not.toContain('-160px');
  });

  it('stops at both ends instead of wrapping', () => {
    open(0);
    press('ArrowLeft');
    swipe(340);
    expect(title()).toBe('one.png');

    press('ArrowRight');
    press('ArrowRight');
    press('ArrowRight');
    expect(title()).toBe('three.png');
    swipe(60);
    expect(title()).toBe('three.png');
  });

  // A viewer with nowhere to step must not step: a lone picture sliding under the
  // thumb would be reporting a gallery that is not there.
  it('does not swipe a picture that is alone', () => {
    open(0, [pictures[0]]);
    swipe(60);
    expect(title()).toBe('one.png');
    // The picture moved with the drag and stays there. A gallery slide goes home.
    expect(stage()?.style.transform).toMatch(/^translate3d\(-140px, 0px, 0(?:px)?\) scale\(1\)$/);
    expect(document.querySelector('[aria-live="polite"]')?.textContent).not.toContain('of 1');
  });
});

it('dismisses the composer keyboard when opening a transcript image', () => {
  act(() => root.render(<>
    <div contentEditable />
    <ExpandableImage src="blob:chart" alt="chart.png" className="size-8" />
  </>));
  const composer = host.querySelector<HTMLElement>('[contenteditable]')!;
  composer.focus();
  expect(document.activeElement).toBe(composer);
  act(() => control('Open chart.png full screen').click());
  expect(document.querySelector('dialog[open]')).not.toBeNull();
  expect(document.activeElement).not.toBe(composer);
});

describe('the carousel is the gallery', () => {
  /** Tiles of these widths, 10 px apart. jsdom has no layout. */
  const layOut = (strip: HTMLElement, widths: number[]) => {
    let left = 0;
    widths.forEach((width, at) => {
      Object.defineProperties(strip.children[at], { offsetLeft: { value: left }, offsetWidth: { value: width } });
      left += width + 10;
    });
  };

  it('moves by whole pictures and stops at each end', () => {
    act(() => root.render(
      <MediaCarousel summary="3 images"><MediaTile>a</MediaTile><MediaTile>b</MediaTile><MediaTile>c</MediaTile></MediaCarousel>,
    ));
    const strip = host.querySelector<HTMLElement>('[role="group"][aria-label="3 images"]')!;
    const previous = () => host.querySelector<HTMLButtonElement>('[aria-label="Previous images"]')!;
    const next = () => host.querySelector<HTMLButtonElement>('[aria-label="Next images"]')!;
    expect([previous().disabled, next().disabled]).toEqual([true, true]);

    Object.defineProperties(strip, { clientWidth: { value: 400 }, scrollWidth: { value: 900 } });
    layOut(strip, [240, 440, 200]);
    strip.scrollTo = ((options: ScrollToOptions) => {
      strip.scrollLeft = Math.min(500, Math.max(0, options.left ?? 0));
      strip.dispatchEvent(new Event('scroll', { bubbles: true }));
    }) as typeof strip.scrollTo;
    act(() => { strip.dispatchEvent(new Event('scroll', { bubbles: true })); });
    expect([previous().disabled, next().disabled]).toEqual([true, false]);
    act(() => next().click());
    expect(strip.scrollLeft).toBe(250);
    expect([previous().disabled, next().disabled]).toEqual([false, false]);
    act(() => next().click());
    expect([previous().disabled, next().disabled]).toEqual([false, true]);
    act(() => previous().click());
    expect(strip.scrollLeft).toBe(250);
    act(() => previous().click());
    expect(strip.scrollLeft).toBe(0);
  });

  // User report: the row moved under a finger, but not under the mouse.
  it('follows a mouse drag to a whole picture and does not open the one under it', () => {
    act(() => root.render(
      <MediaCarousel summary="3 images">
        {[0, 1, 2].map((at) => (
          <MediaTile key={at}>
            <ExpandableImage src={`blob:drag-${at}`} alt={`drag-${at}.png`} className="size-8" galleryAt={at} />
          </MediaTile>
        ))}
      </MediaCarousel>,
    ));
    const strip = host.querySelector<HTMLElement>('[role="group"][aria-label="3 images"]')!;
    Object.defineProperties(strip, { clientWidth: { value: 400 }, scrollWidth: { value: 900 } });
    layOut(strip, [240, 440, 200]);
    const scrollTo = vi.fn();
    strip.scrollTo = scrollTo as typeof strip.scrollTo;
    const picture = control('Open drag-0.png full screen');
    const now = vi.spyOn(performance, 'now').mockReturnValue(0);
    const mouse = (type: string, clientX: number, buttons: number) => act(() => {
      picture.dispatchEvent(new PointerEvent(type, { pointerId: 1, pointerType: 'mouse', clientX, buttons, bubbles: true }));
    });
    try {
      mouse('pointerdown', 300, 1);
      mouse('pointermove', 100, 1);
      expect(strip.scrollLeft).toBe(200);
      now.mockReturnValue(1000);
      mouse('pointerup', 100, 0);
      act(() => { picture.dispatchEvent(new MouseEvent('click', { detail: 1, bubbles: true, cancelable: true })); });
    } finally {
      now.mockRestore();
    }
    expect(scrollTo).toHaveBeenCalledExactlyOnceWith({ left: 250 });
    expect(document.querySelector('dialog[open]')).toBeNull();

    mouse('pointerdown', 300, 1);
    mouse('pointerup', 300, 0);
    act(() => picture.click());
    expect(document.querySelector('dialog[open]')).not.toBeNull();
  });

  it('hands a tapped tile the pictures laid out beside it', () => {
    act(() =>
      root.render(
        <MediaCarousel summary="2 images · 16B">
          {[0, 1].map((at) => (
            <MediaTile key={at}>
              <ExpandableImage
                src={`blob:pic-${at}`}
                alt={`pic-${at}.png`}
                className="size-8"
                galleryAt={at}
              />
            </MediaTile>
          ))}
        </MediaCarousel>,
      ),
    );

    act(() => control('Open pic-0.png full screen').click());
    expect(document.querySelector('[aria-live="polite"]')?.textContent).toContain('1 of 2');
    expect(document.querySelector('[aria-label="Pen"]')).toBeNull();
    act(() => {
      window.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowRight' }));
    });
    expect(document.querySelector('dialog[open] h2')?.textContent).toBe('pic-1.png');
    expect(document.querySelector('[aria-label="Pen"]')).toBeNull();
  });

  // The viewer hands the flattened result back to the slot the trigger owns, so
  // an editable picture that had walked to a neighbour would replace the wrong
  // attachment: it stays a single-picture viewer.
  it('does not step an editable picture', () => {
    act(() =>
      root.render(
        <MediaCarousel summary="2 images · 16B">
          {[0, 1].map((at) => (
            <MediaTile key={at}>
              <ExpandableImage
                src={`blob:edit-${at}`}
                alt={`edit-${at}.png`}
                className="size-8"
                galleryAt={at}
                onApply={() => undefined}
              />
            </MediaTile>
          ))}
        </MediaCarousel>,
      ),
    );

    act(() => control('Open edit-0.png full screen').click());
    expect(document.querySelector('[aria-live="polite"]')?.textContent).not.toContain('of 2');
    act(() => {
      window.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowRight' }));
    });
    expect(document.querySelector('dialog[open] h2')?.textContent).toBe('edit-0.png');
  });
});
