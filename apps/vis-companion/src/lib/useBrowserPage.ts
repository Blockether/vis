import type { BrowserProfiles } from './browser-profiles';
import type { BrowserUiCommand } from './browser-command';
import { useCallback, useContext, useLayoutEffect, useRef, useState, type RefObject } from 'react';
import { flushSync } from 'react-dom';
import { isPrivateLink } from './private-links';
import { browserCovered, BrowserContext, type BrowserAction } from './browser-control';
import { randomUuid } from './uuid';
import type { BrowserReply, PageHandle } from '@/components/DesktopPage';

export type Diagnostic = 'snapshot' | 'console' | 'network.list' | 'trace.start' | 'trace.stop' | 'trace.analyze' | 'heap.snapshot';

type Page = {
  profiles?: BrowserProfiles;
  inspecting: boolean;
  privatePage: boolean;
  focused: boolean;
  url: string;
  proxy: string | null;
  back?: string;
  forward?: string;
  loading: boolean;
  error: string;
  desktop: boolean;
  obstructed: boolean;
  go(url: string, delta?: number, navigate?: boolean): void;
};

type Action = BrowserAction | BrowserUiCommand;

function destination(page: Page, command: Action) {
  switch (command.kind) {
    case 'back': return { url: page.back, delta: -1 };
    case 'forward': return { url: page.forward, delta: 1 };
    case 'navigate': return { url: command.url, delta: 0 };
    case 'reload': return { url: page.url, delta: 0 };
  }
}

export function useBrowserPage(slot: string, native: RefObject<PageHandle | null>, page: Page) {
  const control = useContext(BrowserContext);
  const tabs = control?.enabled && !page.privatePage ? control.tabs : null;
  // The owner grants code execution for one visible document, independently of tab control.
  const [javascript, setJavascript] = useState(false);
  const grant = useRef(false);
  const allowJavascript = useCallback((enabled: boolean) => {
    grant.current = enabled;
    setJavascript(enabled);
  }, []);
  const frame = useRef<HTMLIFrameElement>(null);
  const current = useRef(page);
  const receive = useRef<((reply: BrowserReply) => void) | null>(null);
  const port = useRef<MessagePort | null>(null);
  const ready = useRef<(() => void) | null>(null);
  const channel = useRef<((command: Action, signal: AbortSignal) => Promise<string>) | null>(null);
  const connected = !!tabs || page.inspecting;
  useLayoutEffect(() => {
    if (grant.current && (!tabs || !page.focused || page.loading || page.error || current.current.url !== page.url)) {
      allowJavascript(false);
    }
    current.current = page;
    if (!page.loading || !page.focused || page.obstructed) ready.current?.();
  });

  const disconnect = useCallback(() => {
    if (grant.current) allowJavascript(false);
    port.current?.postMessage({ id: randomUuid(), command: { kind: 'detach' } });
    port.current?.close();
    port.current = null;
  }, [allowJavascript]);

  useLayoutEffect(() => {
    if (!connected) return;
    let closed = false;
    let cancel: (() => void) | undefined;
    let attached = false;
    const info = () => {
      const { url, focused, loading } = current.current;
      return { address: url.split(/[?#]/, 1)[0], focused, loading };
    };
    let busy = false;
    async function run(command: Action, signal: AbortSignal) {
      // The local inspector and the agent share a single reply channel.
      if (busy) throw new Error('A Browser command is running. Refresh after it finishes.');
      busy = true;
      return execute(command, signal).finally(() => { busy = false; });
    }
    async function execute(command: Action, signal: AbortSignal) {
      const available = () => !closed && !signal.aborted && !document.hidden &&
        current.current.focused && !current.current.obstructed && !browserCovered();
      if (!available()) throw new Error('Return to the visible Browser page first.');
      if (command.kind === 'evaluate' && (!grant.current || current.current.loading)) {
        throw new Error('JavaScript is off. Only the owner can choose Allow JS on this page.');
      }
      const move = destination(current.current, command);
      const url = move ? move.url : current.current.url;
      if (!url) throw new Error(move ? 'No page in that direction.' : 'Navigate to a website first.');
      if (new URL(url).origin === location.origin) throw new Error('Open a website outside Vis.');
      const { desktop } = current.current;
      if (!desktop && isPrivateLink(url)) throw new Error('Use the desktop Browser for this address.');
      if (move) {
        disconnect();
        // Commit the navigation before checking loading, even on a busy UI thread.
        flushSync(() => current.current.go(url, move.delta, command.kind === 'navigate'));
      }
      if (available() && current.current.loading) {
        await new Promise<void>(resolve => {
          function finish() {
            clearTimeout(timer);
            ready.current = null;
            signal.removeEventListener('abort', finish);
            resolve();
          }
          const timer = setTimeout(finish, 12000);
          ready.current = finish;
          signal.addEventListener('abort', finish, { once: true });
        });
      }
      const state = current.current;
      if (!available() || !state.url || state.error || state.loading) {
        throw new Error('Browser closed, changed, or did not finish loading.');
      }
      if (move) return 'Page opened. Use browser.snapshot(tab) to read it.';
      if (url !== state.url) throw new Error('Page changed. Take another snapshot.');
      if (command.kind === 'screenshot') {
        if (!desktop || !native.current) throw new Error('Page capture requires the macOS desktop Browser.');
        const image = await native.current.capture();
        if (!available() || url !== current.current.url) throw new Error('The active page changed during capture.');
        return image;
      }
      if (command.kind === 'back' || command.kind === 'forward' || command.kind === 'reload' || command.kind === 'navigate') {
        throw new Error('Invalid navigation.');
      }
      if (desktop && command.kind === 'find-in-page') throw new Error('Use native find on desktop.');
      const id = randomUuid();
      return new Promise<string>((resolve, reject) => {
        function finish(ok: boolean, text: string) {
          window.clearTimeout(timer);
          signal.removeEventListener('abort', abort);
          receive.current = null;
          cancel = undefined;
          if (!available()) reject(new Error('Tab changed. Check the page before retrying.'));
          else if (command.kind === 'evaluate' && (!grant.current || current.current.url !== url)) reject(new Error('Page or JavaScript permission changed.'));
          else if (ok) resolve(text.slice(0, 8192));
          else reject(new Error(text.slice(0, 256)));
        }
        const abort = () => finish(false, 'Browser control stopped.');
        cancel = abort;
        signal.addEventListener('abort', abort, { once: true });
        const timer = window.setTimeout(() => {
          disconnect();
          finish(false, desktop
            ? 'No answer from Browser. Check the page before retrying.'
            : 'No response. Use the desktop Browser or enable the Vis bridge on your site.');
        }, desktop || command.kind === 'wait' || command.kind === 'network.wait' || command.kind === 'evaluate' ? 5000 : 1600);
        receive.current = reply => {
          if (reply?.kind !== 'browser' || reply.id !== id || typeof reply.ok !== 'boolean' || typeof reply.text !== 'string') return;
          finish(reply.ok, reply.text);
        };
        if (desktop && command.kind !== 'find-in-page') {
          if (!native.current) return abort();
          attached = true;
          native.current.send({ kind: 'browser', id, command });
          return;
        }
        // Never send a field value to a new document. Only an explicit observation can attach.
        if (!port.current && (command.kind === 'find-in-page' || command.kind === 'snapshot' || command.kind === 'find' || command.kind === 'wait' ||
          command.kind === 'console' || command.kind === 'network.list' || command.kind === 'heap.snapshot' ||
          command.kind === 'trace.start')) {
          const iframe = frame.current;
          if (!iframe?.contentWindow) return abort();
          const target = new URL(current.current.proxy ?? url).origin;
          if (!current.current.proxy && new URL(iframe.src).origin !== target) {
            return finish(false, 'Use the desktop Browser to control this page.');
          }
          const channel = new MessageChannel();
          port.current = channel.port1;
          port.current.onmessage = event => receive.current?.(event.data);
          const origin = iframe.getAttribute('sandbox')?.split(/\s+/).includes('allow-same-origin') ? target : '*';
          iframe.contentWindow.postMessage({ kind: 'vis.browser' }, { targetOrigin: origin, transfer: [channel.port2] });
        }
        if (!port.current) return finish(false, 'Take a snapshot of the visible tab first.');
        port.current.postMessage({ id, command });
      });
    }
    channel.current = run;
    function availableProfiles() {
      const { profiles, focused, obstructed } = current.current;
      if (!profiles || !focused || obstructed || document.hidden || browserCovered()) throw new Error('Focus an unprotected Browser tab first.');
      return profiles;
    }
    const detach = tabs?.attach(slot, { info, run,
      ...(current.current.profiles && {
        profile: current.current.profiles.current.name,
        profiles: () => {
          const { current: selected, rows } = availableProfiles();
          return [selected.name, ...rows.filter(row => row.id !== selected.id).map(row => row.name)];
        },
        switchProfile: (name: string) => {
          const profiles = availableProfiles();
          const row = profiles.rows.find(item => item.name === name);
          if (!row) throw new Error('Unknown profile.');
          profiles.select(row.id);
        },
      }),
    });
    return () => {
      closed = true;
      channel.current = null;
      ready.current?.();
      detach?.();
      disconnect();
      if (attached) native.current?.send({ kind: 'browser', id: randomUuid(), command: { kind: 'detach' } });
      cancel?.();
    };
  }, [slot, tabs, native, connected, disconnect]);

  const inspect = useCallback(async (kind: Diagnostic, signal: AbortSignal) => {
    if (!channel.current) throw new Error('Open a visible page first.');
    return channel.current({ kind }, signal);
  }, []);

  const searchFrame = useCallback(async (text: string, backwards: boolean, signal: AbortSignal) => {
    if (!channel.current) throw new Error('Open a visible page first.');
    const answer = await channel.current({ kind: 'find-in-page', text, backwards }, signal);
    const data: unknown = JSON.parse(answer);
    if (!data || typeof data !== 'object' || !('current' in data) || !('total' in data) ||
      typeof data.current !== 'number' || typeof data.total !== 'number') throw new Error('Search result unavailable.');
    return data.total ? data.current + '/' + data.total : 'No matches';
  }, []);

  return { control, frame, inspect, searchFrame, disconnect, javascript, allowJavascript, reply: (event: BrowserReply) => receive.current?.(event) };
}
