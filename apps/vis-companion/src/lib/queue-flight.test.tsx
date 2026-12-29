// @vitest-environment jsdom
import { act, cleanup, render } from '@testing-library/react';
import { useRef } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { MOTION_KEY } from './list-motion';
import { FLIGHT_MS, QueueFlight } from './queue-flight';
import type { QueuedTurn } from './types';

const turn = (turnId: string, request: string, sending?: boolean): QueuedTurn =>
  ({ turnId, request, preview: request, attachments: [], ...(sending && { sending }) });
const waiting = turn('q1', 'First');
const sent = turn('sending:1', 'Second', true);

function Footer({ queued, open = false, sid = 's', live, taken = [] }: {
  queued: QueuedTurn[]; open?: boolean; sid?: string; live?: QueuedTurn; taken?: QueuedTurn[];
}) {
  const root = useRef<HTMLDivElement>(null);
  return (
    <div>
      <div role="region" aria-label="Transcript">
        {live && <article data-live="true" data-turn-id={live.turnId}>
          <article data-search-side="request"><div data-search-text>{live.request}</div></article>
          {taken.map((item) => <div key={item.turnId} data-queued-turn={item.turnId}>{item.request}</div>)}
        </article>}
      </div>
      <footer>
        <div ref={root}>
          <QueueFlight root={root} sid={sid} queued={queued} open={open} listId="list" />
          <button type="button" aria-controls="list">Queued</button>
          <div id="list">{queued.map((item) => <p key={item.turnId} {...{ [MOTION_KEY]: item.turnId }}>{item.preview}</p>)}</div>
        </div>
        <div data-composer-card><div role="textbox" aria-label="Message" tabIndex={0} /></div>
      </footer>
    </div>
  );
}

let reduced = false;
let played: { node: HTMLElement; frames: Keyframe[]; options: KeyframeAnimationOptions; end: () => void }[] = [];
const ghosts = () => document.querySelectorAll('[data-queue-flight]');
const playedOn = (key: string) => played.filter(({ node }) => node.getAttribute(MOTION_KEY) === key);

beforeEach(() => {
  reduced = false;
  played = [];
  HTMLElement.prototype.animate = function (this: HTMLElement, frames: Keyframe[], options: KeyframeAnimationOptions) {
    const animation = { cancel: () => {}, onfinish: null as (() => void) | null };
    played.push({ node: this, frames, options, end: () => animation.onfinish?.() });
    return animation;
  } as unknown as HTMLElement['animate'];
  window.matchMedia = ((query: string) => ({ matches: reduced && query.includes('reduce') })) as typeof window.matchMedia;
});
afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  delete (HTMLElement.prototype as Partial<HTMLElement>).animate;
});

// User request: a message that goes to the queue shows its way there.
it('flies a sent message from the composer to the folded queue', () => {
  const view = render(<Footer queued={[waiting]} />);
  expect(ghosts()).toHaveLength(0);
  view.rerender(<Footer queued={[waiting, sent]} />);
  expect(ghosts()).toHaveLength(1);
  expect(ghosts()[0]).toHaveTextContent('Second');
  expect(ghosts()[0]).toHaveAttribute('aria-hidden', 'true');
  act(() => played.find(({ node }) => node === ghosts()[0])!.end());
  expect(ghosts()).toHaveLength(0);
  expect(played.at(-1)!.node).toBe(view.getByRole('button'));
});

it('keeps the row hidden until the message lands, also when the gateway names it on the way', () => {
  const view = render(<Footer open queued={[waiting]} />);
  view.rerender(<Footer open queued={[waiting, sent]} />);
  expect(playedOn('sending:1')[0].frames[0]).toEqual({ opacity: 0 });
  view.rerender(<Footer open queued={[waiting, turn('q2', 'Second')]} />);
  expect(playedOn('q2')[0].frames[0]).toEqual({ opacity: 0 });
  expect(playedOn('q2')[0].options.duration).toBeLessThanOrEqual(FLIGHT_MS);
  expect(ghosts()).toHaveLength(1);
  act(() => played.find(({ node }) => node === ghosts()[0])!.end());
  expect(played.at(-1)!.node).toHaveAttribute(MOTION_KEY, 'q2');
});

it('stays still for another device, another session and reduced motion', () => {
  const view = render(<Footer queued={[]} />);
  view.rerender(<Footer queued={[waiting]} />);
  view.rerender(<Footer sid="other" queued={[sent]} />);
  reduced = true;
  view.rerender(<Footer sid="other" queued={[sent, turn('sending:2', 'Third', true)]} />);
  expect(ghosts()).toHaveLength(0);
});

it('removes the message on its way when the footer goes away', () => {
  const view = render(<Footer queued={[]} />);
  view.rerender(<Footer queued={[sent]} />);
  view.unmount();
  expect(ghosts()).toHaveLength(0);
});

// User request: a message that leaves the queue jumps to its place in the chat.
describe('from the queue to the chat', () => {
  const next = turn('q2', 'Second');
  const frame = () => act(() => new Promise<void>((resolve) => { requestAnimationFrame(() => resolve()); }));
  const flying = () => Array.from(ghosts(), (ghost) => ghost.textContent);
  beforeEach(() => {
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.getAttribute('role') === 'region') return new DOMRect(0, 0, 300, 200);
      const isRow = this.hasAttribute(MOTION_KEY);
      return new DOMRect(0, isRow ? 250 : 100, 300, 20);
    });
  });

  it('flies from the row that the same update removes', async () => {
    const view = render(<Footer open queued={[waiting, next]} />);
    view.rerender(<Footer open queued={[next]} live={waiting} />);
    const place = view.container.querySelector('[data-search-text]')!;
    expect(played.find(({ node }) => node === place)!.frames[0]).toEqual({ opacity: 0 });
    await frame();
    expect(flying()).toEqual(['First']);
    const flight = played.find(({ node }) => node === ghosts()[0])!;
    expect(flight.frames[0].transform).toBe('translate(0px, 150px) scale(1)');
    expect(flight.frames[1].transform).toBe('translate(0px, 0px)');
    act(() => flight.end());
    expect(flying()).toEqual([]);
    expect(played.at(-1)!.node).toBe(place);
  });

  it('waits for the step that takes a message of the same turn', async () => {
    const view = render(<Footer queued={[waiting, next]} />);
    view.rerender(<Footer queued={[]} live={waiting} />);
    await frame();
    expect(flying()).toEqual(['First']);
    view.rerender(<Footer queued={[]} live={waiting} taken={[next]} />);
    await frame();
    await frame();
    expect(flying()).toEqual(['First', 'Second']);
  });

  it('stays still for a deleted message, a place out of view, another session and reduced motion', async () => {
    const view = render(<Footer queued={[waiting, next]} />);
    view.rerender(<Footer queued={[next]} />);
    await frame();
    expect(flying()).toEqual([]);
    view.rerender(<Footer sid="other" queued={[]} live={next} />);
    await frame();
    expect(flying()).toEqual([]);
    view.rerender(<Footer sid="other" queued={[waiting]} />);
    reduced = true;
    view.rerender(<Footer sid="other" queued={[]} live={waiting} />);
    await frame();
    expect(flying()).toEqual([]);
    reduced = false;
    vi.mocked(HTMLElement.prototype.getBoundingClientRect).mockImplementation(function (this: HTMLElement) {
      return this.getAttribute('role') === 'region' ? new DOMRect(0, 0, 300, 200) : new DOMRect(0, 400, 300, 20);
    });
    view.rerender(<Footer sid="other" queued={[next]} />);
    view.rerender(<Footer sid="other" queued={[]} live={next} />);
    await frame();
    expect(flying()).toEqual([]);
  });

  it('stops waiting and flying when the footer goes away', async () => {
    const view = render(<Footer queued={[waiting, next]} />);
    view.rerender(<Footer queued={[]} live={waiting} />);
    await frame();
    view.unmount();
    expect(flying()).toEqual([]);
  });
});
