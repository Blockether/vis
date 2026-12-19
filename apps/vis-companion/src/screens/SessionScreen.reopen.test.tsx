// @vitest-environment jsdom
import { act, fireEvent, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { writeParked } from '../lib/parked';
import { noteReaderGesture } from '../lib/reader-gesture';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const SHELL = 800;
const TURN_PX = 10_000;
const TURNS = 30;

function transcript(count: number) {
  return Array.from({ length: count }, (_unused, index) => {
    const position = index + 1;
    return {
      turn_id: `t${position}`,
      request: `question ${position}`,
      status: 'completed',
      iterations: [
        {
          position,
          id: `i${position}`,
          assistant_prose: `answer ${position}`,
          forms: [],
        },
      ],
    };
  });
}

function mountedTurns(viewport: HTMLElement): number {
  return (viewport.textContent?.match(/question \d+/g) ?? []).length;
}

/** Model the transcript geometry that React has mounted for this frame. */
function measure(viewport: HTMLElement): void {
  let top = 0;
  const height = () => mountedTurns(viewport) * TURN_PX + SHELL;
  Object.defineProperty(viewport, 'scrollHeight', {
    configurable: true,
    get: height,
  });
  Object.defineProperty(viewport, 'clientHeight', {
    configurable: true,
    get: () => SHELL,
  });
  Object.defineProperty(viewport, 'scrollTop', {
    configurable: true,
    get: () => top,
    set: (value: number) => {
      top = value;
    },
  });
  viewport.scrollTo = ((options: ScrollToOptions) => {
    top = Math.max(0, Math.min(options.top ?? top, height() - SHELL));
  }) as HTMLElement['scrollTo'];
}

function installFrames() {
  const frames: FrameRequestCallback[] = [];
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    frames.push(callback);
    return frames.length;
  });
  vi.stubGlobal('cancelAnimationFrame', () => {});
  return async () => {
    for (let round = 0; round < 120; round += 1) {
      const due = frames.splice(0);
      if (!due.length) return;
      await act(async () => {
        for (const callback of due) callback(0);
      });
    }
  };
}

function fromEnd(viewport: HTMLElement): number {
  return viewport.scrollHeight - viewport.scrollTop - SHELL;
}

async function openSession(count = TURNS) {
  const paint = installFrames();
  const view = renderSessionScreen({
    session: sessionFixture({ id: 'reading-history', status: 'running' }),
    client: { transcript: () => Promise.resolve(transcript(count)) },
  });
  const viewport = screen.getByRole('region', { name: 'Transcript' });
  measure(viewport);
  await act(async () => {});
  await paint();
  return { view, viewport, paint };
}

describe('opening an existing session', () => {
  afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  it('keeps the transcript covered until the saved step mounts inside its row', async () => {
    const key = JSON.stringify(['transcript', 'http://gateway.example.com', 'step-restore']);
    writeParked(key, { id: 't1', index: 0, offset: 0, step: 'late', stepOffset: 0 });
    const paint = installFrames();
    const view = renderSessionScreen({
      session: sessionFixture({ id: 'step-restore' }),
      client: { transcript: async () => transcript(1) },
    });
    await act(async () => {});
    const row = view.container.querySelector('[data-turn-id="t1"]')!;
    expect(row).toBeInTheDocument();
    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    const step = document.createElement('div');
    step.dataset.searchParts = 'late';
    row.append(step);
    await paint();
    expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument();
    writeParked(key, null);
    view.unmount();
  });

  it('returns to the same pixel inside the turn and forgets it at the end', async () => {
    const rect = HTMLElement.prototype.getBoundingClientRect;
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      const box = this.closest<HTMLElement>('[data-keeps-reading-position]');
      if (!box || !this.dataset.turnId) return rect.call(this);
      const index = [...box.querySelectorAll('[data-turn-id]')].indexOf(this);
      const top = index * TURN_PX - box.scrollTop;
      return { top, bottom: top + TURN_PX, height: TURN_PX } as DOMRect;
    });
    const first = await openSession();

    noteReaderGesture();
    first.viewport.scrollTop = first.viewport.scrollHeight - SHELL - 39_637;
    fireEvent.scroll(first.viewport);
    await first.paint();
    expect(fromEnd(first.viewport)).toBe(39_637);
    window.dispatchEvent(new Event("pagehide"));
    window.dispatchEvent(new Event("pageshow"));
    first.view.unmount();

    // A reply arrived below the reader while the session was closed.
    const second = await openSession(TURNS + 1);

    expect(fromEnd(second.viewport)).toBe(39_637 + TURN_PX);
    noteReaderGesture();
    second.viewport.scrollTop += 39_637 + TURN_PX;
    fireEvent.scroll(second.viewport);
    await second.paint();
    second.view.unmount();

    const third = await openSession();
    expect(fromEnd(third.viewport)).toBe(0);
    third.view.unmount();
  });
});
