import { useEffectEvent, useImperativeHandle, useLayoutEffect, useRef, useSyncExternalStore, type Ref } from 'react';
import { useVisitState } from '../lib/review-memory';
import { currentPrivateRoute, proxyOptions, watchPrivateLinks, type HostInvoke } from '../lib/private-links';

export type Selection = { label: string; path: string };
export type PageEvent = { kind: 'load'; url: string; loading: boolean } | ({ kind: 'selection'; url: string } & Selection) | { kind: 'cancel' };
type Bounds = { x: number; y: number; width: number; height: number };
type Navigation = { kind: 'back' | 'forward' | 'reload' } | { kind: 'navigate'; url: string }
  | { kind: 'annotate'; active: boolean } | { kind: 'zoom'; factor: number };
type Action = Navigation | { kind: 'route'; route: ReturnType<typeof proxyOptions> | null } | { kind: 'hide' | 'close' } | { kind: 'place'; bounds: Bounds };
export type PageHandle = { send: (action: Navigation) => void };

type Props = {
  ref: Ref<PageHandle>;
  session: string;
  invoke: HostInvoke;
  active: boolean;
  userAgent: string | null;
  scale: number;
  url: string;
  onPage: (event: PageEvent) => void;
  onError: () => void;
};

// Keep a tab's command order across reloads and user-agent changes.
// Other tabs never wait for this tab's native view.
function nativeTab() {
  const panel = Array.from(crypto.getRandomValues(new Uint8Array(16)));
  panel[6] = (panel[6] & 15) | 64;
  panel[8] = (panel[8] & 63) | 128;
  let pending = Promise.resolve();
  function enqueue(task: () => Promise<unknown>, failed: () => void) {
    pending = pending.then(task).then(() => {}, failed);
  }
  return { panel, enqueue };
}

function measure(node: HTMLElement): Bounds | null {
  const box = node.getBoundingClientRect();
  if (!box.width || !box.height || document.hidden) return null;
  const pixels = (value: number) => Math.round(value * window.devicePixelRatio);
  return { x: pixels(box.left), y: pixels(box.top), width: pixels(box.width), height: pixels(box.height) };
}

export function DesktopPage({ ref, session, invoke, active, url, userAgent, scale, onPage, onError }: Props) {
  const [{ panel, enqueue }] = useVisitState(session + ':native', nativeTab);
  const slot = useRef<HTMLDivElement>(null);
  const position = useRef<() => void>(() => {});
  const route = useSyncExternalStore(watchPrivateLinks, currentPrivateRoute);
  const current = useEffectEvent(() => ({ active, url, route, scale, onPage, onError }));
  const attached = useRef(false);
  const connected = useRef(route);
  useImperativeHandle(ref, () => ({
    send(action) {
      enqueue(() => invoke('browser_panel_update', { panel, action }), onError);
    },
  }), [invoke, onError, panel, enqueue]);

  useLayoutEffect(() => {
    const node = slot.current!;
    let disposed = false;
    attached.current = false;
    let previous: Bounds | null = null;
    let lastScale = 1;
    const failed = () => { if (!disposed) current().onError(); };
    const update = (action: Action) => enqueue(() => invoke('browser_panel_update', { panel, action }), failed);
    const place = () => {
      // A native child sits above the HTML layer, including menus and dialogs.
      const covered = document.querySelector('[role="dialog"],[role="alertdialog"],[role="menu"],[role="listbox"],[data-slot="popover-content"]');
      const bounds = current().active && !covered ? measure(node) : null;
      if (!bounds) {
        if (previous) update({ kind: 'hide' });
      } else if (!attached.current) {
        attached.current = true;
        connected.current = current().route;
        enqueue(async () => {
          if (disposed) return;
          type Host = Window & { __TAURI__?: { core: { Channel: new(handler: (page: PageEvent) => void) => unknown } } };
          const Channel = (window as Host).__TAURI__?.core.Channel;
          if (!Channel) throw new Error('Desktop channel unavailable.');
          const events = new Channel((page) => {
            if (!disposed) current().onPage(page);
          });
          const route = current().route;
          return invoke('browser_panel_open', { panel, url: current().url, bounds, events, userAgent, route: route && proxyOptions(route) });
        }, failed);
      } else if (!previous || bounds.x !== previous.x || bounds.y !== previous.y ||
        bounds.width !== previous.width || bounds.height !== previous.height) {
        update({ kind: 'place', bounds });
      }
      if (bounds && lastScale !== current().scale) {
        lastScale = current().scale;
        update({ kind: 'zoom', factor: lastScale });
      }
      previous = bounds;
    };
    position.current = place;
    const resize = new ResizeObserver(place);
    resize.observe(node);
    const overlays = new MutationObserver(place);
    overlays.observe(document.body, { childList: true });
    window.addEventListener('resize', place);
    document.addEventListener('scroll', place, true);
    document.addEventListener('visibilitychange', place);
    place();
    return () => {
      disposed = true;
      resize.disconnect();
      overlays.disconnect();
      window.removeEventListener('resize', place);
      document.removeEventListener('scroll', place, true);
      document.removeEventListener('visibilitychange', place);
      if (attached.current) update({ kind: 'close' });
      attached.current = false;
    };
  }, [invoke, userAgent, panel, enqueue]);

  useLayoutEffect(() => {
    if (!attached.current || route === connected.current) return;
    connected.current = route;
    const action: Action = { kind: 'route', route: route && proxyOptions(route) };
    enqueue(() => invoke('browser_panel_update', { panel, action }), onError);
  }, [invoke, route, onError, panel, enqueue]);
  useLayoutEffect(() => position.current());
  return <div ref={slot} className="min-h-0 flex-1" />;
}
