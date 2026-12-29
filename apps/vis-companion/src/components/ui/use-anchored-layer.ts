import { useLayoutEffect, useRef, type RefObject } from 'react';
import { EDGE_MARGIN, menuPosition } from '../../lib/anchored-menu';

/**
 * Hide every other branch from assistive tools while a panel is open; restore only
 * attributes we own. This is `aria-hidden`, not `inert`: `inert` restyles the whole
 * page behind on open and again on close, and the scrim already takes every press.
 */
function isolateLayer(node: HTMLDivElement | null) {
  if (!node?.isConnected) return;
  const changed: Element[] = [];
  for (let branch: Element = node; branch.parentElement; branch = branch.parentElement) {
    for (const sibling of branch.parentElement.children) {
      if (
        sibling !== branch &&
        !sibling.hasAttribute('aria-hidden') &&
        !sibling.matches('[aria-live]') &&
        !sibling.querySelector('[aria-live]')
      ) {
        sibling.setAttribute('aria-hidden', 'true');
        changed.push(sibling);
      }
    }
    if (branch.parentElement === node.ownerDocument.body) break;
  }
  return () => changed.forEach((element) => element.removeAttribute('aria-hidden'));
}

/** The part of its frame that an open panel can fill: the `70vh` that `menuPosition` places. */
const PANEL_SHARE = 0.7;

/** Match the root and every submenu to the part above the keyboard. */
export function visibleFrame(box: DOMRect) {
  const visible = window.visualViewport;
  const top = visible ? Math.max(box.top, visible.offsetTop) : box.top;
  const bottom = visible && visible.height > 0 ? Math.min(box.bottom, visible.offsetTop + visible.height) : box.bottom;
  return { left: box.left, top, bottom, width: box.width, height: Math.max(bottom - top, 0) };
}

export function panelLimit(height: number, maxHeight: number) {
  return height > 0 ? Math.min(maxHeight, Math.floor(height * PANEL_SHARE)) : maxHeight;
}

/** Focus `option` and show it inside the scrolling `list`. Move no other scroller. */
export function showOption(list: HTMLElement, option: HTMLElement) {
  option.focus({ preventScroll: true });
  if (option.offsetTop < list.scrollTop) list.scrollTop = option.offsetTop;
  else if (option.offsetTop + option.offsetHeight > list.scrollTop + list.clientHeight) {
    list.scrollTop = option.offsetTop + option.offsetHeight - list.clientHeight;
  }
}

/** What a panel that opens beside its trigger needs from its owner. */
type AnchoredLayer = {
  isOpen: boolean;
  /** The full-frame scrim that holds the panel. It mounts on `document.body`. */
  layerRef: RefObject<HTMLDivElement | null>;
  panelRef: RefObject<HTMLElement | null>;
  triggerRef: RefObject<HTMLElement | null>;
  /** The tallest the panel grows before it scrolls inside itself, in CSS pixels. */
  maxHeight: number;
  /** Make the panel at least as wide as its trigger. */
  isTriggerWide: boolean;
  /** `end` lines the right edges up, for a trigger at the right end of a bar. */
  align?: 'start' | 'end';
  /** Move the focus into the panel. This runs after the first placement, before the paint. */
  onOpen: (panel: HTMLElement) => void;
  /** A press outside the layer and the trigger closed the panel. Close it in the owner's state. */
  onOutsidePress: () => void;
  /** The panel closed for any reason. The page already shows to assistive tools again. */
  onClose: (trigger: HTMLElement) => void;
};

/**
 * Keep an open panel beside its trigger. The panel follows the scroll, the resize and
 * the phone keyboard, hides the page from assistive tools and closes on a press outside.
 * `Select` and the calendar field share it, so both open in the same frame and place.
 */
export function useAnchoredLayer(options: AnchoredLayer) {
  // The owner makes new callbacks on each render. The open panel reads the latest ones.
  const latest = useRef(options);
  useLayoutEffect(() => {
    latest.current = options;
  });
  const { isOpen } = options;
  // The press outlives the panel. Recover focus after close unless the press moved it.
  const outsideTrigger = useRef<HTMLElement | null>(null);
  useLayoutEffect(() => {
    const trigger = outsideTrigger.current;
    outsideTrigger.current = null;
    if (isOpen || !trigger) return;
    const recovery = window.setTimeout(() => {
      const active = document.activeElement;
      if (trigger.isConnected && (!active || active === document.body)) trigger.focus({ preventScroll: true });
    }, 0);
    return () => window.clearTimeout(recovery);
  }, [isOpen]);

  useLayoutEffect(() => {
    const { layerRef, panelRef, triggerRef } = latest.current;
    const layer = layerRef.current;
    const panel = panelRef.current;
    const trigger = triggerRef.current;
    if (!isOpen || !layer || !panel || !trigger) return;
    // Measure once before the first paint, so the panel shows beside its trigger at once.
    const place = () => {
      const box = layer.getBoundingClientRect();
      // The keyboard can cover the foot of the layer. Place the panel in the part that shows.
      const frame = visibleFrame(box);
      const anchor = trigger.getBoundingClientRect();
      const { maxHeight, isTriggerWide, align = 'start' } = latest.current;
      const cap = panelLimit(frame.height, maxHeight);
      if (isTriggerWide) {
        const room = frame.width > 0 ? frame.width - 2 * EDGE_MARGIN : anchor.width;
        panel.style.minWidth = `${Math.min(anchor.width, room)}px`;
      }
      panel.style.maxHeight = `${cap}px`;
      const width = panel.offsetWidth;
      // `menuPosition` aligns right edges. At `start` this right edge starts the panel where
      // its trigger starts; at `end` the panel ends where its trigger ends.
      const right = align === 'end' ? anchor.right - frame.left : anchor.left - frame.left + width;
      const at = menuPosition(
        { top: anchor.top - frame.top, bottom: anchor.bottom - frame.top, right },
        width,
        { width: frame.width, height: frame.height },
        panel.offsetHeight,
      );
      if (!at) return;
      panel.style.left = `${at.left}px`;
      panel.style.top = at.top === undefined ? '' : `${at.top + frame.top - box.top}px`;
      panel.style.bottom = at.bottom === undefined ? '' : `${at.bottom + box.bottom - frame.bottom}px`;
      if (at.maxHeight !== undefined) panel.style.maxHeight = `${Math.min(cap, at.maxHeight)}px`;
    };
    place();
    latest.current.onOpen(panel);
    // Hide the page only after the focus left it: a hidden branch must not hold the focus.
    const restore = isolateLayer(layer);
    const onScroll = (event: Event) => {
      if (!(event.target instanceof Node && layer.contains(event.target))) place();
    };
    // The scrim takes a real press. This listener catches a press on a layer above the scrim.
    const onOutsidePress = (event: Event) => {
      const target = event.target;
      if (!(target instanceof Node) || layer.contains(target) || trigger.contains(target)) return;
      outsideTrigger.current = trigger;
      latest.current.onOutsidePress();
    };
    const viewport = window.visualViewport;
    window.addEventListener('resize', place);
    viewport?.addEventListener('resize', place);
    viewport?.addEventListener('scroll', place);
    document.addEventListener('scroll', onScroll, true);
    document.addEventListener('pointerdown', onOutsidePress, true);
    return () => {
      window.removeEventListener('resize', place);
      viewport?.removeEventListener('resize', place);
      viewport?.removeEventListener('scroll', place);
      document.removeEventListener('scroll', onScroll, true);
      document.removeEventListener('pointerdown', onOutsidePress, true);
      restore?.();
      latest.current.onClose(trigger);
    };
  }, [isOpen]);
}
