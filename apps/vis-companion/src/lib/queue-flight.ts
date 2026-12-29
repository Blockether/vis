import { Component, type RefObject } from 'react';

import { MOTION_KEY, wantsMotion } from './list-motion';
import { plainMarkdown } from './markdown-source';
import type { QueuedTurn } from './types';

/** How long a sent message takes from the composer to the queue, in milliseconds. */
export const FLIGHT_MS = 420;
const LANDING_MS = 700;
const PULSE_MS = 180;
/** How long a message that left the queue waits for its place in the transcript. */
const ARRIVAL_MS = 3_000;

type Queue = { sid: string; queued: readonly QueuedTurn[]; open: boolean; listId: string };
/** A message that left the queue, with the place where it stood. */
type Departure = { item: QueuedTurn; from: DOMRect; isRow: boolean };
type Flight = { turnId: string; request: string; endsAt: number; animation: Animation };

const GHOST_CLASS = 'pointer-events-none absolute left-0 top-0 z-20 max-w-[70%] origin-top-left truncate border border-accent-edge '
  + 'bg-input px-(--layout-sm) py-(--layout-xs) face-app type-trace-copy text-dialog-foreground';

function rowOf(root: HTMLElement, turnId: string): HTMLElement | undefined {
  return Array.from(root.querySelectorAll<HTMLElement>(`[${MOTION_KEY}]`))
    .find((node) => node.getAttribute(MOTION_KEY) === turnId);
}

/** The row takes its place at once, but shows only when the message lands on it. */
function hideRow(row: HTMLElement | undefined, duration: number) {
  if (duration > 0) row?.animate([{ opacity: 0 }, { opacity: 0, offset: 0.8 }, { opacity: 1 }], { duration });
}

/** The text that flies. */
function ghostOf(host: HTMLElement, item: QueuedTurn): HTMLElement {
  const ghost = host.ownerDocument.createElement('div');
  ghost.dataset.queueFlight = '';
  ghost.setAttribute('aria-hidden', 'true');
  ghost.className = GHOST_CLASS;
  ghost.textContent = plainMarkdown(item.preview) || item.attachments.map((file) => file.filename).join(', ');
  host.append(ghost);
  return ghost;
}

/** Name a place on the screen inside `host`. */
function placeIn(host: HTMLElement) {
  const origin = host.getBoundingClientRect();
  return (box: DOMRect, lift = 0) =>
    `translate(${box.left - origin.left - host.clientLeft}px, ${box.top - origin.top - host.clientTop - lift}px)`;
}

/** The message in the running turn: its request, or a message that a step of the turn took. */
function arrivalOf(pane: HTMLElement, turnId: string): HTMLElement | undefined {
  for (const turn of pane.querySelectorAll<HTMLElement>('[data-live="true"][data-turn-id]')) {
    if (turn.dataset.turnId === turnId) {
      const request = turn.querySelector<HTMLElement>('[data-search-side="request"]');
      return request?.querySelector<HTMLElement>('[data-search-text]') ?? request ?? undefined;
    }
    const taken = Array.from(turn.querySelectorAll<HTMLElement>('[data-queued-turn]'))
      .find((node) => node.dataset.queuedTurn === turnId);
    if (taken) return taken;
  }
}

/** The messages on their way to and from one queue. It lives outside React: only the browser animates it. */
class QueueFlights {
  private seen: { sid: string; ids: ReadonlySet<string> } | null = null;
  private readonly flights = new Map<HTMLElement, Flight>();
  private isOpen = false;
  private readonly waits = new Set<() => void>();

  stop() {
    for (const end of this.waits) end();
    for (const [ghost, { animation }] of this.flights) {
      animation.onfinish = null;
      animation.cancel();
      ghost.remove();
    }
    this.flights.clear();
  }

  update(root: HTMLElement | null, { sid, queued, open, listId }: Queue) {
    this.isOpen = open;
    const before = this.seen;
    const ids = new Set(queued.map((item) => item.turnId));
    this.seen = { sid, ids };
    const footer = root?.closest('footer');
    if (!root || !footer || before?.sid !== sid) return;
    const fresh = queued.filter((item) => !before.ids.has(item.turnId));
    if (!fresh.length) return;

    // The gateway can name the row while its message is still on the way.
    for (const [ghost, flight] of this.flights) {
      if (ids.has(flight.turnId)) continue;
      const named = fresh.find((item) => !item.sending && item.request === flight.request);
      if (!named) continue;
      this.flights.set(ghost, { ...flight, turnId: named.turnId });
      if (open) hideRow(rowOf(root, named.turnId), flight.endsAt - performance.now());
    }

    const editor = footer.querySelector('[data-composer-card] [role="textbox"]');
    if (!editor || typeof footer.animate !== 'function' || !wantsMotion(footer.ownerDocument.defaultView)) return;
    const control = () => root.querySelector<HTMLElement>(`[aria-controls="${listId}"]`);
    for (const item of fresh) {
      if (!item.sending) continue;
      const list = root.querySelector<HTMLElement>(`[id="${listId}"]`);
      if (open && list) list.scrollTop = list.scrollHeight;
      const row = open ? rowOf(root, item.turnId) : undefined;
      const target = row ?? control();
      if (!target) continue;
      hideRow(row, FLIGHT_MS);

      const ghost = ghostOf(footer, item);
      const at = placeIn(footer);
      const from = editor.getBoundingClientRect();
      const to = target.getBoundingClientRect();
      const animation = ghost.animate([
        { transform: at(from), opacity: 1 },
        { transform: at(from, 14), opacity: 1, offset: 0.25 },
        { transform: `${at(to)} scale(${row ? 1 : 0.25})`, opacity: row ? 0.5 : 0.15 },
      ], { duration: FLIGHT_MS, easing: 'cubic-bezier(.3, 0, .2, 1)' });
      this.flights.set(ghost, { turnId: item.turnId, request: item.request, endsAt: performance.now() + FLIGHT_MS, animation });
      animation.onfinish = () => {
        const turnId = this.flights.get(ghost)?.turnId ?? item.turnId;
        this.flights.delete(ghost);
        ghost.remove();
        const landed = this.isOpen ? rowOf(root, turnId) : undefined;
        if (landed) {
          landed.animate([{ backgroundColor: 'var(--color-accent-surface)' }, { backgroundColor: 'transparent' }],
            { duration: LANDING_MS, easing: 'ease-out' });
        } else {
          control()?.animate([{ transform: 'translateY(6px)', opacity: 0 }, { transform: 'none', opacity: 1 }],
            { duration: PULSE_MS, easing: 'ease-out' });
        }
      };
    }
  }

  /** Fly the messages that left the queue to their places in the transcript, once each one shows there. */
  depart(root: HTMLElement | null, departures: readonly Departure[]) {
    const pane = root?.closest('footer')?.parentElement;
    if (!pane || pane.ownerDocument.hidden) return;
    let waiting = departures.filter((departure) => !this.land(pane, departure));
    if (!waiting.length) return;
    const observer = new MutationObserver(() => {
      waiting = waiting.filter((departure) => !this.land(pane, departure));
      if (!waiting.length) end();
    });
    const timer = window.setTimeout(() => end(), ARRIVAL_MS);
    const end = () => {
      observer.disconnect();
      window.clearTimeout(timer);
      this.waits.delete(end);
    };
    this.waits.add(end);
    observer.observe(pane, { childList: true, subtree: true });
  }

  /** Start one flight. False while the transcript does not show the message. */
  private land(pane: HTMLElement, { item, from, isRow }: Departure): boolean {
    const target = arrivalOf(pane, item.turnId);
    if (!target) return false;
    // The message takes its place at once, but shows when its text lands there.
    const cover = target.animate([{ opacity: 0 }, { opacity: 0, offset: 0.8 }, { opacity: 1 }], { duration: FLIGHT_MS });
    // The transcript follows its end before the next frame, so the place is right only then.
    const frame = requestAnimationFrame(() => {
      this.waits.delete(drop);
      const to = target.getBoundingClientRect();
      const view = (target.closest('[role="region"]') ?? pane).getBoundingClientRect();
      if (!target.isConnected || to.top < view.top || to.top >= view.bottom) {
        cover.cancel();
        return;
      }
      const ghost = ghostOf(pane, item);
      const at = placeIn(pane);
      const animation = ghost.animate([
        { transform: `${at(from)} scale(${isRow ? 1 : 0.25})`, opacity: isRow ? 1 : 0.15 },
        { transform: at(to), opacity: 1, offset: 0.85 },
        { transform: at(to), opacity: 0 },
      ], { duration: FLIGHT_MS, easing: 'cubic-bezier(.3, 0, .2, 1)' });
      this.flights.set(ghost, { turnId: item.turnId, request: item.request, endsAt: performance.now() + FLIGHT_MS, animation });
      animation.onfinish = () => {
        this.flights.delete(ghost);
        ghost.remove();
        target.animate([{ backgroundColor: 'var(--color-accent-surface)' }, { backgroundColor: 'transparent' }],
          { duration: LANDING_MS, easing: 'ease-out' });
      };
    });
    const drop = () => {
      cancelAnimationFrame(frame);
      cover.cancel();
      this.waits.delete(drop);
    };
    this.waits.add(drop);
    return true;
  }
}

/**
 * Fly a message that this device sends from the composer to the queue: to its row in an open
 * list, else to the queue control. Only a stand-in row starts that flight, so a message from
 * another device or an earlier visit stays still. When a queued message goes into a turn, it
 * flies on to its place in the transcript. Reduced motion turns both off.
 *
 * A class, because only `getSnapshotBeforeUpdate` can measure a row that this commit removes.
 */
export class QueueFlight extends Component<Queue & { root: RefObject<HTMLElement | null> }> {
  private readonly flights = new QueueFlights();

  componentDidMount() {
    this.flights.update(this.props.root.current, this.props);
  }

  getSnapshotBeforeUpdate(before: Readonly<Queue>): Departure[] {
    const { root: { current: root }, sid, queued } = this.props;
    if (!root || before.sid !== sid || before.queued === queued) return [];
    if (typeof root.animate !== 'function' || !wantsMotion(root.ownerDocument.defaultView)) return [];
    const ids = new Set(queued.map((item) => item.turnId));
    const control = root.querySelector<HTMLElement>(`[aria-controls="${before.listId}"]`);
    return before.queued.flatMap((item) => {
      if (item.sending || ids.has(item.turnId)) return [];
      const row = before.open ? rowOf(root, item.turnId) : undefined;
      const node = row ?? control;
      return node ? [{ item, from: node.getBoundingClientRect(), isRow: !!row }] : [];
    });
  }

  componentDidUpdate(before: Readonly<Queue>, _: unknown, departures: Departure[]) {
    if (before.sid !== this.props.sid) this.flights.stop();
    this.flights.update(this.props.root.current, this.props);
    if (departures.length) this.flights.depart(this.props.root.current, departures);
  }

  componentWillUnmount() {
    this.flights.stop();
  }

  render() {
    return null;
  }
}
