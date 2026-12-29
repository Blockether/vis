import type { BrowserCommand } from '../lib/browser-command';
import { browserCovered } from '../lib/browser-control';
import { useEffectEvent, useImperativeHandle, useLayoutEffect, useRef, useSyncExternalStore, type Ref } from 'react';
import { useVisitState } from '../lib/review-memory';
import { currentPrivateRoute, proxyOptions, watchPrivateLinks, type HostInvoke } from '../lib/private-links';

export type Selection = { label: string; path: string };
export type BrowserReply = { kind: 'browser'; id: string; ok: boolean; text: string; reset?: boolean };
export type PageEvent = BrowserReply | { kind: 'load'; url: string; loading: boolean } | ({ kind: 'selection'; url: string } & Selection) | { kind: 'cancel' };
type Bounds = { x: number; y: number; width: number; height: number };
type Navigation = { kind: 'browser'; id: string; command: BrowserCommand } | { kind: 'back' | 'forward' | 'reload' } | { kind: 'navigate'; url: string }
  | { kind: 'annotate'; active: boolean } | { kind: 'zoom'; factor: number };
type Action = Navigation | { kind: 'route'; route: ReturnType<typeof proxyOptions> | null } | { kind: 'hide' | 'close' } | { kind: 'place'; bounds: Bounds };
export type PageHandle = {
  send(action: Navigation): void;
  capture(): Promise<string>;
  openDevtools(): Promise<void>;
};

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
  function enqueue(task: () => Promise<unknown>, failed: (error: unknown) => void) {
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

function pageChannel(handler: (page: PageEvent) => void) {
  type Host = Window & { __TAURI__?: { core: { Channel: new(handler: (page: PageEvent) => void) => unknown } } };
  const Channel = (window as Host).__TAURI__?.core.Channel;
  if (!Channel) throw new Error('Desktop channel unavailable.');
  return new Channel(handler);
}

export function DesktopPage({ ref, session, invoke, active, url, userAgent, scale, onPage, onError }: Props) {
  const [{ panel, enqueue }] = useVisitState(session + ':native', nativeTab);
  const slot = useRef<HTMLDivElement>(null);
  const position = useRef<() => void>(() => {});
  const route = useSyncExternalStore(watchPrivateLinks, currentPrivateRoute);
  const current = useEffectEvent(() => ({ active, url, route, scale, onPage, onError }));
  const attached = useRef(false);
  const visible = useRef(false);
  const installed = useRef(false);
  const connected = useRef(route);
  useImperativeHandle(ref, () => ({
    send(action) {
      // The reply timeout is five seconds. Leave time to report an expired command.
      const deadlineMs = Date.now() + 4000;
      enqueue(() => {
        if (action.kind !== 'browser') return invoke('browser_panel_update', { panel, action });
        if (action.command.kind !== 'detach' &&
          (Date.now() >= deadlineMs || !visible.current || document.hidden || browserCovered())) {
          onPage({ kind: 'browser', id: action.id, ok: false, text: 'Command expired or tab is hidden. Check the page and try again.' });
          return Promise.resolve();
        }
        const install = !installed.current;
        if (install && action.command.kind === 'evaluate') {
          onPage({ kind: 'browser', id: action.id, ok: false, text: 'Take a snapshot of the visible tab first.' });
          return Promise.resolve();
        }
        installed.current = action.command.kind !== 'detach';
        const reply = pageChannel(page => {
          if (page.kind === 'browser' && page.reset) installed.current = false;
          onPage(page);
        });
        return invoke('browser_panel_update', { panel, action: { ...action, install, deadlineMs, reply } });
      }, () => {
        installed.current = false;
        onError();
      });
    },
    async openDevtools() {
      const node = slot.current;
      // The menu hides the native child. Place it again once the menu has closed.
      await new Promise(resolve => setTimeout(resolve, 0));
      position.current();
      return new Promise<void>((resolve, reject) => {
        enqueue(async () => {
          if (!node || slot.current !== node || !visible.current || document.hidden || browserCovered()) {
            throw new Error('Focus this Browser tab before opening DevTools.');
          }
          await invoke('browser_panel_update', { panel, action: { kind: 'devtools' } });
          resolve();
        }, error => reject(error instanceof Error ? error : new Error('Could not open DevTools. Focus this tab and try again.')));
      });
    },
    capture() {
      // Only a native response to this owner's request can contain pixels.
      return new Promise<string>((resolve, reject) => {
        const node = slot.current;
        function checkVisible() {
          if (!node || slot.current !== node || !visible.current || document.hidden) {
            throw new Error('The Browser tab is not visible.');
          }
        }
        enqueue(async () => {
          checkVisible();
          const result = await invoke('browser_panel_update', { panel, action: { kind: 'screenshot' } });
          checkVisible();
          if (typeof result !== 'string' || !result.startsWith('data:image/png;base64,')) {
            throw new Error('Browser screenshot unavailable.');
          }
          resolve(result);
        }, error => reject(typeof error === 'string' ? new Error(error) : error));
      });
    },
  }), [invoke, onError, onPage, panel, enqueue]);

  useLayoutEffect(() => {
    const node = slot.current!;
    let disposed = false;
    attached.current = false;
    installed.current = false;
    let previous: Bounds | null = null;
    let lastScale = 1;
    const failed = () => { if (!disposed) current().onError(); };
    const update = (action: Action) => enqueue(() => invoke('browser_panel_update', { panel, action }), failed);
    const place = () => {
      // A native child sits above the HTML layer, including menus and dialogs.
      const covered = browserCovered();
      const bounds = current().active && !covered ? measure(node) : null;
      visible.current = !!bounds;
      if (!bounds) {
        if (previous) update({ kind: 'hide' });
      } else if (!attached.current) {
        attached.current = true;
        connected.current = current().route;
        enqueue(async () => {
          if (disposed) return;
          const events = pageChannel((page) => {
            if (disposed) return;
            if (page.kind === 'load') installed.current = false;
            current().onPage(page);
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
      visible.current = false;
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
