import { useEffectEvent, useImperativeHandle, useLayoutEffect, useRef, useSyncExternalStore, type Ref } from 'react';
import { currentPrivateRoute, proxyOptions, watchPrivateLinks, type HostInvoke } from '../lib/private-links';

export type Selection = { label: string; path: string };
export type PageEvent = { kind: 'load'; url: string; loading: boolean } | ({ kind: 'selection' } & Selection) | { kind: 'cancel' };
type Bounds = { x: number; y: number; width: number; height: number };
type Navigation = { kind: 'back' | 'forward' | 'reload' } | { kind: 'navigate'; url: string }
  | { kind: 'annotate'; active: boolean } | { kind: 'zoom'; factor: number };
type Action = Navigation | { kind: 'hide' | 'close' } | { kind: 'place'; bounds: Bounds };
export type PageHandle = { send: (action: Navigation) => void };

type Props = {
  ref: Ref<PageHandle>;
  invoke: HostInvoke;
  active: boolean;
  url: string;
  onPage: (event: PageEvent) => void;
  onError: () => void;
};

// A closing session must release the native view before another session opens it.
let pending = Promise.resolve();
function enqueue(task: () => Promise<unknown>, failed: () => void) {
  pending = pending.then(task).then(() => {}, failed);
}

function measure(node: HTMLElement): Bounds | null {
  const box = node.getBoundingClientRect();
  if (!box.width || !box.height || document.hidden) return null;
  const pixels = (value: number) => Math.round(value * window.devicePixelRatio);
  return { x: pixels(box.left), y: pixels(box.top), width: pixels(box.width), height: pixels(box.height) };
}

export function DesktopPage({ ref, invoke, active, url, onPage, onError }: Props) {
  const slot = useRef<HTMLDivElement>(null);
  const position = useRef<() => void>(() => {});
  const route = useSyncExternalStore(watchPrivateLinks, currentPrivateRoute);
  const current = useEffectEvent(() => ({ active, url, onPage, onError }));
  useImperativeHandle(ref, () => ({
    send(action) {
      enqueue(() => invoke('browser_panel_update', { action }), onError);
    },
  }), [invoke, onError]);

  useLayoutEffect(() => {
    const node = slot.current!;
    let disposed = false;
    let opened = false;
    let previous: Bounds | null = null;
    const failed = () => { if (!disposed) current().onError(); };
    const update = (action: Action) => enqueue(() => invoke('browser_panel_update', { action }), failed);
    const place = () => {
      // A native child sits above the HTML layer, including menus and dialogs.
      const covered = document.querySelector('[role="dialog"],[role="alertdialog"],[role="menu"],[data-slot="popover-content"]');
      const bounds = current().active && !covered ? measure(node) : null;
      if (!bounds) {
        if (previous) update({ kind: 'hide' });
      } else if (!opened) {
        opened = true;
        enqueue(async () => {
          if (disposed) return;
          type Host = Window & { __TAURI__?: { core: { Channel: new(handler: (page: PageEvent) => void) => unknown } } };
          const Channel = (window as Host).__TAURI__?.core.Channel;
          if (!Channel) throw new Error('Desktop channel unavailable.');
          const events = new Channel((page) => {
            if (!disposed) current().onPage(page);
          });
          return invoke('browser_panel_open', { url: current().url, bounds, events, route: route && proxyOptions(route) });
        }, failed);
      } else if (!previous || bounds.x !== previous.x || bounds.y !== previous.y ||
        bounds.width !== previous.width || bounds.height !== previous.height) {
        update({ kind: 'place', bounds });
      }
      previous = bounds;
    };
    position.current = place;
    const resize = new ResizeObserver(place);
    resize.observe(node);
    const overlays = new MutationObserver(place);
    overlays.observe(document.body, { childList: true });
    window.addEventListener('resize', place);
    document.addEventListener('visibilitychange', place);
    place();
    return () => {
      disposed = true;
      resize.disconnect();
      overlays.disconnect();
      window.removeEventListener('resize', place);
      document.removeEventListener('visibilitychange', place);
      if (opened) update({ kind: 'close' });
    };
  }, [invoke, route]);
  useLayoutEffect(() => position.current(), [active]);
  return <div ref={slot} className="min-h-0 flex-1" />;
}
