// @vitest-environment jsdom
import { act, cleanup, render } from '@testing-library/react';
import { useRef } from 'react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

import { MOTION_KEY } from './list-motion';
import { FLIGHT_MS, useQueueFlight } from './queue-flight';
import type { QueuedTurn } from './types';

const turn = (turnId: string, request: string, sending?: boolean): QueuedTurn =>
  ({ turnId, request, preview: request, attachments: [], ...(sending && { sending }) });
const waiting = turn('q1', 'First');
const sent = turn('sending:1', 'Second', true);

function Footer({ queued, open = false, sid = 's' }: { queued: QueuedTurn[]; open?: boolean; sid?: string }) {
  const root = useRef<HTMLDivElement>(null);
  useQueueFlight(root, { sid, queued, open, listId: 'list' });
  return (
    <footer>
      <div ref={root}>
        <button type="button" aria-controls="list">Queued</button>
        <div id="list">{queued.map((item) => <p key={item.turnId} {...{ [MOTION_KEY]: item.turnId }}>{item.preview}</p>)}</div>
      </div>
      <div data-composer-card><div role="textbox" aria-label="Message" tabIndex={0} /></div>
    </footer>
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
