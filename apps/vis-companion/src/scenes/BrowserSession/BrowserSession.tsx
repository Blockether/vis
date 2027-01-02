import { flushSync } from 'react-dom';
import { useContext, useEffect, useEffectEvent, useRef, useState, type ReactNode } from 'react';
import { ResizablePanel } from '@/components/ResizablePanel';
import { useSessionActive } from '@/lib/session-active';
import { parseCall, BrowserContext, type BrowserClient, browserTabs } from '@/lib/browser-control';
import type { ClientCallResult, ClientCalls } from '@/lib/wire.generated';

const RECONNECT_MS = 5000;
const FIRST_RECHECK_MS = 8;
const ACTIVE_POLL_MS = 150;
const IDLE_POLL_MS = 15_000;

type Props = {
  transport: BrowserClient | null;
  visible: boolean;
  running: boolean;
  executing?: boolean;
  reveal: () => void;
  children: ReactNode;
};

export function BrowserSession({ transport, running, executing, visible, reveal, children }: Props) {
  const active = useSessionActive();
  const [tabs] = useState(browserTabs);
  const wake = useRef<() => void>(() => {});
  const [browserOpen, setBrowserOpen] = useState(false);
  const [restored, restore] = useState(0);
  useEffect(() => {
    function resume(event: PageTransitionEvent) { if (event.persisted) restore(value => value + 1); }
    window.addEventListener('pageshow', resume);
    return () => window.removeEventListener('pageshow', resume);
  }, []);
  const [connected, setConnected] = useState(false);
  const enabled = browserOpen && active && !!transport;
  const [error, setError] = useState('');
  const nextDelay = useEffectEvent((delay: number) => running ? delay : IDLE_POLL_MS);
  const execute = useEffectEvent(async (call: ClientCalls['calls'][number], signal: AbortSignal): Promise<ClientCallResult> => {
    if (!active || !transport || document.hidden || signal.aborted) {
      return { status: 'failure', error: { type: 'BrowserError', message: 'Return to this session to control Browser.' } };
    }
    try {
      const command = parseCall(call);
      const result = await tabs.run(command, reveal, signal);
      if (command.kind === 'page' && command.action.kind === 'screenshot' && typeof result === 'string') {
        signal.throwIfAborted();
        const upload = await transport.publish(result, signal);
        return { status: 'success', result: 'Captured the visible page.', attachments: [upload] };
      }
      return { status: 'success', result };
    } catch (reason) {
      const message = reason instanceof Error ? reason.message : 'Browser command failed.';
      return { status: 'failure', error: { type: 'BrowserError', message: message.slice(0, 256) } };
    }
  });

  // The model can spend seconds writing a block. Wake once when it begins executing.
  useEffect(() => {
    if (executing && enabled && active && !document.hidden) wake.current();
  }, [executing, enabled, active]);
  useEffect(() => {
    if (!enabled || !running || !active) return;
    function resume() { if (!document.hidden) wake.current(); }
    resume();
    document.addEventListener('visibilitychange', resume);
    return () => document.removeEventListener('visibilitychange', resume);
  }, [enabled, running, active]);
  useEffect(() => {
    if (!enabled || !transport) return;
    const client = transport;
    const controller = new AbortController();
    const { signal } = controller;
    let timer: ReturnType<typeof setTimeout>;
    let lease: string | undefined;
    let failures = 0;
    let delay = FIRST_RECHECK_MS;
    const answers = new Map<string, { result: ClientCallResult; acknowledged: boolean }>();
    function release() {
      if (lease) void client.release(lease).catch(() => {});
      lease = undefined;
    }
    async function poll(id: string) {
      // A turn may start while an idle GET is returning its empty snapshot.
      let woken: boolean;
      wake.current = () => { woken = true; };
      while (!signal.aborted) {
        try {
          woken = false;
          const { calls } = await client.pending(id, signal);
          if (signal.aborted) return;
          for (const key of answers.keys()) if (!calls.some(call => call.id === key)) answers.delete(key);
          const call = calls.find(item => !answers.get(item.id)?.acknowledged);
          if (!call) {
            failures = 0;
            if (!woken) break;
            delay = FIRST_RECHECK_MS;
            continue;
          }
          // Retry a lost acknowledgment with the same result, never with a second click.
          const answer = answers.get(call.id) ?? { result: await execute(call, signal), acknowledged: false };
          if (signal.aborted) return;
          answers.set(call.id, answer);
          await client.reply(id, call.id, answer.result, signal);
          answer.acknowledged = true;
          failures = 0;
          delay = FIRST_RECHECK_MS;
          // Recheck the lease and cancellations immediately before the next operation.
        } catch {
          if (signal.aborted) return;
          if (++failures >= 3) {
            reconnect();
            return;
          }
          break;
        }
      }
      if (signal.aborted) return;
      wake.current = () => { clearTimeout(timer); delay = FIRST_RECHECK_MS; void poll(id); };
      timer = setTimeout(() => { void poll(id); }, failures ? 500 : nextDelay(delay));
      delay = Math.min(ACTIVE_POLL_MS, delay * 2);
    }
    function disconnect() {
      controller.abort();
      wake.current = () => {};
      clearTimeout(timer);
      release();
    }
    function reconnect() {
      if (signal.aborted) return;
      release();
      setConnected(false);
      setError('Browser disconnected. Reconnecting…');
      timer = setTimeout(connect, RECONNECT_MS);
    }
    function connect() {
      if (signal.aborted) return;
      void client.connect(signal).then(id => {
        lease = id;
        if (signal.aborted) return release();
        failures = 0;
        setError('');
        // Bind the workspace before the first pending call can arrive.
        flushSync(() => setConnected(true));
        void poll(id);
      }, reason => {
        if (signal.aborted) return;
        setError(reason?.status === 409
          ? 'Browser will reconnect when this session is idle and free of other client extensions.'
          : 'Could not connect Browser to the gateway. Retrying…');
        timer = setTimeout(connect, RECONNECT_MS);
      });
    }
    window.addEventListener('pagehide', disconnect);
    connect();
    return () => {
      window.removeEventListener('pagehide', disconnect);
      disconnect();
      setConnected(false);
      setError('');
    };
  }, [enabled, transport, restored]);

  return <BrowserContext.Provider value={transport ? { enabled: enabled && connected, browserOpen, visible: visible && active, error, setBrowserOpen, tabs } : null}>
    {children}
  </BrowserContext.Provider>;
}

// Keep each live document mounted while the agent is connected, even when the sidebar is collapsed.
export function BrowserDock({ visible, panelKey, docked = false, children }: {
  visible?: boolean; panelKey?: string; docked?: boolean; children: ReactNode;
}) {
  const control = useContext(BrowserContext);
  const open = visible ?? control?.visible ?? false;
  if (!open && !control?.browserOpen) return null;
  // Switching between the phone and desktop layouts must not remount live tabs.
  return <ResizablePanel hidden={!open} panelKey={panelKey} docked={docked}>{children}</ResizablePanel>;
}
