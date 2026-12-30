import { useContext, useEffect, useEffectEvent, useRef, useState, type ReactNode } from 'react';
import { useBrowserPreferences } from '@/lib/browser-preferences';
import { ResizablePanel } from '@/components/ConversationPanel/ConversationPanel';
import { useSessionActive } from '@/lib/session-active';
import { parseCall, BrowserContext, type BrowserClient, browserTabs } from '@/lib/browser-control';
import type { ClientCallResult, ClientCalls } from '@/lib/wire.generated';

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
  const [prefs] = useBrowserPreferences();
  const [granted, enable] = useState(false);
  const enabled = granted && prefs.agentControl;
  // Restoring the preference must never restore a previous lease.
  if (!prefs.agentControl && granted) enable(false);
  const [status, setStatus] = useState('');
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
    function stop(message: string) {
      if (signal.aborted) return;
      setError(message);
      enable(false);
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
          if (++failures >= 3) return stop('Agent control disconnected. Allow control again to reconnect.');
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
    function pageHide() {
      disconnect();
      // A back/forward cache restore must require fresh permission.
      setStatus('');
      enable(false);
    }
    window.addEventListener('pagehide', pageHide);
    void client.connect(signal).then(id => {
      lease = id;
      if (signal.aborted) return release();
      setStatus('Agent control on');
      void poll(id);
    }, reason => {
      stop(reason?.status === 409
        ? 'Allow control when this session is idle and free of other client extensions.'
        : 'Could not enable agent control. Connect as the gateway owner and try again.');
    });
    return () => {
      window.removeEventListener('pagehide', pageHide);
      disconnect();
    };
  }, [enabled, transport]);

  function toggle() {
    setError('');
    setStatus(enabled ? '' : 'Connecting agent…');
    enable(!enabled);
  }
  return <BrowserContext.Provider value={transport && prefs.agentControl ? { enabled, visible: visible && active, status, error, toggle, tabs } : null}>
    {children}
  </BrowserContext.Provider>;
}

// Keep each live document mounted while the agent is connected, even when the sidebar is collapsed.
export function BrowserDock({ visible, panelKey, docked = false, children }: {
  visible?: boolean; panelKey?: string; docked?: boolean; children: ReactNode;
}) {
  const control = useContext(BrowserContext);
  const open = visible ?? control?.visible ?? false;
  if (!open && !control?.enabled) return null;
  // Switching between the phone and desktop layouts must not remount live tabs.
  return <ResizablePanel hidden={!open} panelKey={panelKey} docked={docked}>{children}</ResizablePanel>;
}
