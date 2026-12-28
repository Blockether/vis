import { useLayoutEffect, useState, type RefObject } from 'react';

import { MOTION_KEY, wantsMotion } from './list-motion';
import { plainMarkdown } from './markdown-source';
import type { QueuedTurn } from './types';

/** How long a sent message takes from the composer to the queue, in milliseconds. */
export const FLIGHT_MS = 420;
const LANDING_MS = 700;
const PULSE_MS = 180;

type Queue = { sid: string; queued: readonly QueuedTurn[]; open: boolean; listId: string };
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

/** The messages on their way to one queue. It lives outside React: only the browser animates it. */
class QueueFlights {
  private seen: { sid: string; ids: ReadonlySet<string> } | null = null;
  private readonly flights = new Map<HTMLElement, Flight>();
  private isOpen = false;

  stop() {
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

      const ghost = footer.ownerDocument.createElement('div');
      ghost.dataset.queueFlight = '';
      ghost.setAttribute('aria-hidden', 'true');
      ghost.className = GHOST_CLASS;
      ghost.textContent = plainMarkdown(item.preview) || item.attachments.map((file) => file.filename).join(', ');
      footer.append(ghost);
      const origin = footer.getBoundingClientRect();
      const at = (box: DOMRect, lift = 0) =>
        `translate(${box.left - origin.left - footer.clientLeft}px, ${box.top - origin.top - footer.clientTop - lift}px)`;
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
}

/**
 * Fly a message that this device sends from the composer to the queue: to its row in an open
 * list, else to the queue control. Only a stand-in row starts a flight, so a message from
 * another device or an earlier visit stays still. Reduced motion turns the effect off.
 */
export function useQueueFlight(rootRef: RefObject<HTMLElement | null>, { sid, queued, open, listId }: Queue) {
  const [flights] = useState(() => new QueueFlights());
  useLayoutEffect(() => () => flights.stop(), [flights, sid]);
  useLayoutEffect(() => {
    flights.update(rootRef.current, { sid, queued, open, listId });
  }, [flights, rootRef, sid, queued, open, listId]);
}
