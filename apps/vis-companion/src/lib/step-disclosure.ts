import { useLayoutEffect, useRef, useState } from 'react';
import { useChunkDisclosure } from './chunk-hold';

const perFrame = 4;
const pending = new Map<HTMLElement, () => void>();
let frame: number | undefined;
let immediate: HTMLElement | undefined;

function visible(button: HTMLElement, rect: DOMRect) {
  const scroller = button.closest('[data-keeps-reading-position]')?.getBoundingClientRect();
  return rect.bottom > Math.max(0, scroller?.top ?? 0)
    && rect.top < Math.min(window.innerHeight, scroller?.bottom ?? Infinity);
}

// Read positions before any panel grows. Opening a step can push its neighbours off screen.
function drain() {
  frame = undefined;
  immediate = undefined;
  const shown: HTMLElement[] = [];
  const rest: HTMLElement[] = [];
  for (const button of pending.keys()) {
    if (visible(button, button.getBoundingClientRect())) shown.push(button);
    else if (rest.length < perFrame) rest.push(button);
    if (shown.length === perFrame) break;
  }
  for (const button of [...shown, ...rest].slice(0, perFrame)) {
    const mount = pending.get(button);
    pending.delete(button);
    mount?.();
  }
  if (pending.size) frame = requestAnimationFrame(drain);
}

function cancel(button: HTMLElement | null) {
  if (!button) return;
  pending.delete(button);
  if (immediate === button) immediate = undefined;
  if (!pending.size && !immediate && frame !== undefined) {
    cancelAnimationFrame(frame);
    frame = undefined;
  }
}

function enqueue(button: HTMLElement, mount: () => void) {
  const rect = button.getBoundingClientRect();
  if (!rect.height && !button.ownerDocument.documentElement.clientHeight) return false;
  frame ??= requestAnimationFrame(drain);
  if (!immediate && visible(button, rect)) {
    immediate = button;
    return false;
  }
  pending.set(button, mount);
  return true;
}

export function useStepDisclosure(key: string) {
  const [open, setOpen] = useChunkDisclosure(key);
  const [waiting, setWaiting] = useState(false);
  const requested = useRef(open);
  const trigger = useRef<HTMLElement | null>(null);
  useLayoutEffect(() => () => cancel(trigger.current), []);
  function toggle(button: HTMLElement) {
    trigger.current = button;
    const next = !requested.current;
    requested.current = next;
    if (!next) cancel(button);
    setWaiting(next && enqueue(button, () => setWaiting(false)));
    setOpen(next);
  }
  return { open, waiting, ready: open && !waiting, toggle };
}
