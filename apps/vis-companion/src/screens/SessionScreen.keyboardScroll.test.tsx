// @vitest-environment jsdom
import { act, fireEvent, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { renderSessionScreen, sessionFixture, turnRow, turnStep } from './session-screen-harness';
import { noteReaderGesture } from '../lib/reader-gesture';
import { flushParked } from '../lib/parked';

const keyboardInset = vi.hoisted(() => new Set<(inset: number) => void>());

vi.mock('../lib/viewport', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../lib/viewport')>()),
  watchKeyboardInset: (listener: (inset: number) => void) => {
    keyboardInset.add(listener);
    return () => keyboardInset.delete(listener);
  },
}));

/** The shell driver publishes how much of the bottom edge the keyboard covers. */
function insetIs(inset: number): void {
  for (const listener of keyboardInset) listener(inset);
}

// Regression, user report ("sometimes I tap somewhere in the middle of the
// screen and the whole thing shoots off"): a tap outside the composer is what
// takes the iOS keyboard DOWN, the shell grows back by the keyboard's height,
// and a reader parked in history was moved by that entire height — measured on
// an iPhone 17 Pro simulator, 274 px of a 568 px screen, in one frame, for a
// tap that asked for nothing. Raising the keyboard moved them the same way.

/** The transcript's own height; it never changes here — only the shell does. */
const TRANSCRIPT = 46_000;
/** The scroller with no keyboard, and what the keyboard takes off its bottom. */
const SHELL = 800;
const KEYBOARD = 274;

function transcript() {
  return [1, 2, 3].map((position) => turnRow({
    turn_id: `t${position}`,
    request: `question ${position}`,
    status: 'completed',
    steps: [turnStep(`t${position}`, 1, { status: 'done', assistant_prose: `answer ${position}` })],
  }));
}

/** ResizeObserver, reduced to "fire the callbacks watching this element". */
function installObserver(): (element: Element) => void {
  const watchers: { target: Element; run: () => void }[] = [];
  vi.stubGlobal(
    'ResizeObserver',
    class {
      private readonly callback: () => void;
      constructor(callback: () => void) {
        this.callback = callback;
      }
      observe(target: Element) {
        watchers.push({ target, run: () => this.callback() });
      }
      unobserve() {}
      disconnect() {}
      takeRecords() {
        return [];
      }
    },
  );
  return (element) => {
    for (const watcher of watchers) {
      if (watcher.target === element) watcher.run();
    }
  };
}

/**
 * The geometry a browser would have measured, with the shell's height in one
 * place and every write to the scroller recorded: the report is about pixels
 * that moved on their own, so the test watches the writes, not just the end
 * state.
 */
function measure(viewport: HTMLElement, shell: { height: number }, moves: number[]): void {
  let top = 0;
  Object.defineProperty(viewport, 'scrollHeight', {
    configurable: true,
    get: () => TRANSCRIPT,
  });
  Object.defineProperty(viewport, 'clientHeight', {
    configurable: true,
    get: () => shell.height,
  });
  Object.defineProperty(viewport, 'scrollTop', {
    configurable: true,
    get: () => top,
    set: (value: number) => {
      top = value;
      moves.push(value);
    },
  });
}

/** The window the keyboard leaves behind, which is what `shellViewportHeight` reads. */
function shellIs(height: number): void {
  Object.defineProperty(window, 'innerHeight', {
    configurable: true,
    value: height,
  });
}

/** Frames run by hand, so a "keyboard" is exactly as long as it says. */
function installFrames() {
  const frames: FrameRequestCallback[] = [];
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    frames.push(callback);
    return frames.length;
  });
  vi.stubGlobal('cancelAnimationFrame', () => {});
  return async () => {
    const due = frames.splice(0);
    await act(async () => {
      for (const callback of due) callback(0);
    });
  };
}

/** Is the jump-down offer on screen? */
function latestOffered(): boolean {
  return !!screen.queryByRole('button', { name: /\d+ messages?/ });
}

describe("the keyboard against the reader's place", () => {
  afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
    flushParked();
    Reflect.deleteProperty(window, 'innerHeight');
  });

  it('does not follow a growing disclosure after its first scroll correction near the end', async () => {
    const paint = installFrames();
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'disclosure' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const feed = screen.getByRole('feed');
    const shell = { height: SHELL };
    measure(viewport, shell, []);
    await paint();
    const toggle = document.createElement('button');
    toggle.dataset.disclosureToggle = '';
    feed.append(toggle);
    viewport.scrollTop = TRANSCRIPT - SHELL - 10;
    fireEvent.click(toggle);
    viewport.scrollTop += 4;
    fireEvent.scroll(viewport);
    await paint();
    const held = viewport.scrollTop;
    shell.height -= 300;
    act(() => resize(feed));
    expect(viewport.scrollTop).toBe(held);
  });

  it('does not scroll the text for a stuck heading that no scroll can move', async () => {
    const paint = installFrames();
    installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'stuck' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    measure(viewport, { height: SHELL }, []);
    await paint();
    const toggle = document.createElement('button');
    toggle.dataset.disclosureToggle = '';
    screen.getByRole('feed').append(toggle);
    let top = 23;
    toggle.getBoundingClientRect = () => new DOMRect(0, top, 80, 24);
    viewport.scrollTop = 9_000;
    fireEvent.click(toggle);
    // The next panel is taller, so the heading sticks at its full distance from the edge.
    top = 70;
    await paint();
    await paint();
    expect(viewport.scrollTop).toBe(9_000);
  });

  it('does not follow the text below a body that leaves', async () => {
    const paint = installFrames();
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'leaves' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const feed = screen.getByRole('feed');
    measure(viewport, { height: SHELL }, []);
    viewport.getBoundingClientRect = () => new DOMRect(0, 0, 393, SHELL);
    await paint();
    const at = (element: Element, top: number, height: number) => {
      element.getBoundingClientRect = () => new DOMRect(0, top, 393, height);
    };
    const [toggle, body, below] = ['button', 'p', 'p'].map((name) => document.createElement(name));
    toggle.dataset.disclosureToggle = '';
    toggle.style.position = 'sticky';
    feed.replaceChildren(toggle, body, below);
    at(toggle, 0, 40);
    at(body, -100, 300);
    at(below, 200, 100);
    viewport.scrollTop = 9_000;
    toggle.addEventListener('click', () => {
      // React removes the body right after the click.
      queueMicrotask(() => {
        body.remove();
        at(below, 40, 100);
      });
    });
    await act(async () => { fireEvent.click(toggle); });
    act(() => resize(feed));
    await paint();
    act(() => resize(feed));
    expect(viewport.scrollTop).toBe(9_000);
  });

  it('re-pins a reader who is following the end', async () => {
    const paint = installFrames();
    const shell = { height: SHELL };
    shellIs(SHELL);
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'following' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, shell, moves);
    await paint();

    // One settle with nothing moving: the screen learns the geometry it would
    // have measured on the phone before a keyboard was anywhere near it.
    act(() => resize(viewport));
    moves.length = 0;

    // Nobody has touched the scroller: the end is still the anchor, and the
    // keyboard is about to take 274 px of the newest turn with it.
    shell.height = SHELL - KEYBOARD;
    shellIs(SHELL - KEYBOARD);
    act(() => resize(viewport));

    expect(viewport.scrollTop).toBe(TRANSCRIPT - (SHELL - KEYBOARD));
  });

  it('leaves a reader in history exactly where they are', async () => {
    const paint = installFrames();
    const shell = { height: SHELL };
    shellIs(SHELL);
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'parked' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, shell, moves);
    await paint();

    // One settle with nothing moving: the screen learns the geometry it would
    // have measured on the phone before a keyboard was anywhere near it.
    act(() => resize(viewport));
    moves.length = 0;

    // The reader drags back into history and stops reading the end.
    noteReaderGesture();
    viewport.scrollTop = 20_000;
    fireEvent.scroll(viewport);
    await paint();
    moves.length = 0;

    // Tapping the composer raises the keyboard: the scroller loses its bottom
    // 274 px, and every line the reader is looking at keeps its exact y.
    shell.height = SHELL - KEYBOARD;
    shellIs(SHELL - KEYBOARD);
    act(() => resize(viewport));
    expect(viewport.scrollTop).toBe(20_000);

    // Tapping anywhere outside the composer takes it down again — the tap in
    // the report. Same answer: nothing moves.
    shell.height = SHELL;
    shellIs(SHELL);
    act(() => resize(viewport));
    expect(viewport.scrollTop).toBe(20_000);

    expect(moves).toEqual([]);
  });

  it.each([32, 500])('keeps the live gap or the reading position when queuing %i px from the end', async (distance) => {
    const paint = installFrames();
    const box = { height: SHELL };
    shellIs(SHELL);
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ status: 'running', live: true, current_turn_id: 'live' }),
      client: {
        transcript: async () => transcript(),
        cachedRunningTurn: () => ({
          seq: 1,
          turn: { id: 'live', request: 'first', startedAt: Date.now(), status: 'running' },
        }),
        submitTurn: async () => ({ turn_id: 'next', status: 'queued' }),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    measure(viewport, box, []);
    await paint();
    act(() => resize(viewport));
    const composer = screen.getByLabelText('Message Vis');
    act(() => composer.focus());
    fireEvent.input(composer, { target: { value: 'next' } });
    viewport.scrollTop = TRANSCRIPT - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    viewport.scrollTop -= distance;
    fireEvent.scroll(viewport);
    await paint();

    fireEvent.click(screen.getByRole('button', { name: 'Queue message' }));
    expect(screen.getByRole('region', { name: 'Queued messages' })).toBeInTheDocument();
    box.height -= 65;
    act(() => resize(viewport));
    await paint();
    expect(viewport.scrollTop).toBe(distance === 32 ? TRANSCRIPT - box.height : TRANSCRIPT - SHELL - distance);
  });

  // Regression, user report ("I tap the input on iOS and the Latest pill appears —
  // I am writing a new message, that makes no sense"): nothing scrolled. The
  // keyboard took 274 px off the scroller's bottom, the newest turn stayed exactly
  // where it was, and the offer measured that lost edge as distance the reader had
  // chosen to keep — over the composer they had just tapped to write in.
  it('makes no offer to a reader who taps the composer at the end', async () => {
    const paint = installFrames();
    const shell = { height: SHELL };
    shellIs(SHELL);
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'writing' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, shell, moves);
    await paint();
    act(() => resize(viewport));

    // They are at the newest turn, and a ten-pixel nudge drops follow there: an
    // upward move is "hold this line" however small, so the screen stops chasing
    // and never re-arms while they sit still. The end is on screen; nothing is
    // offered, because there is nowhere to go.
    viewport.scrollTop = TRANSCRIPT - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    viewport.scrollTop -= 10;
    fireEvent.scroll(viewport);
    await paint();
    expect(latestOffered()).toBe(false);

    // Now they tap the composer and the keyboard slides up over the bottom 274 px.
    act(() => (screen.getByLabelText('Message Vis') as HTMLTextAreaElement).focus());
    shell.height = SHELL - KEYBOARD;
    shellIs(SHELL - KEYBOARD);
    act(() => resize(viewport));
    await paint();

    expect(latestOffered()).toBe(false);
    expect(viewport.scrollTop).toBe(TRANSCRIPT - (SHELL - KEYBOARD));
  });

  // Regression, user report: a one-time code sheet over the session raised the
  // number pad, and the transcript above the sheet scrolled by the keyboard's
  // height. The keyboard belongs to the sheet, so the lines must not move.
  it('keeps the lines still for a keyboard that a sheet raised', async () => {
    const paint = installFrames();
    const shell = { height: SHELL };
    shellIs(SHELL);
    const resize = installObserver();
    renderSessionScreen({
      session: sessionFixture({ id: 'sheet' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, shell, moves);
    await paint();
    act(() => resize(viewport));
    viewport.scrollTop = TRANSCRIPT - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    moves.length = 0;

    const sheet = document.createElement('div');
    sheet.setAttribute('role', 'dialog');
    const code = document.createElement('input');
    code.setAttribute('inputmode', 'numeric');
    sheet.append(code);
    document.body.append(sheet);
    try {
      act(() => code.focus());
      // The scroller reaches under this keyboard, so on a phone its box never shrinks.
      act(() => insetIs(KEYBOARD));
      expect(viewport).toHaveAttribute('data-under-keyboard');
      expect(viewport.style.marginBottom).not.toBe('');
      shell.height = SHELL - KEYBOARD;
      shellIs(SHELL - KEYBOARD);
      act(() => resize(viewport));
      await paint();
      expect(moves).toEqual([]);

      // The composer gives up its safe bottom under the keyboard: the box grows by it.
      shell.height = SHELL - KEYBOARD + 34;
      act(() => resize(viewport));
      await paint();
      expect(moves).toEqual([]);

      // The sheet closes, and the keyboard goes down: the end is under the reader again.
      act(() => code.blur());
      shell.height = SHELL;
      shellIs(SHELL);
      act(() => resize(viewport));
      await paint();
      expect(moves.filter((top) => top !== TRANSCRIPT - SHELL)).toEqual([]);
      expect(viewport.scrollTop).toBe(TRANSCRIPT - SHELL);

      act(() => insetIs(0));
      expect(viewport).not.toHaveAttribute('data-under-keyboard');
      expect(viewport.style.marginBottom).toBe('');

      // The composer's own keyboard takes the scroller's bottom.
      act(() => (screen.getByLabelText('Message Vis') as HTMLTextAreaElement).focus());
      act(() => insetIs(KEYBOARD));
      expect(viewport).not.toHaveAttribute('data-under-keyboard');
    } finally {
      sheet.remove();
    }
  });
});
