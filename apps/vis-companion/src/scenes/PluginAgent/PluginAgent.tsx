import { useEffect, useEffectEvent, useState } from 'react';
import { Toggle } from '@/components/Toggle';
import { GatewayError, type GatewayClient } from '@/lib/gateway';
import { useSessionActive } from '@/lib/session-active';
import type { ClientCallResult, ClientCalls, PluginManifest } from '@/lib/wire.generated';
import { workerCall, type PluginState } from '@/plugins/client';
import { pluginExtensions } from '@/plugins/symbols';

const FIRST_RECHECK_MS = 8;
const RETRY_MS = 500;
// The app does not know when a turn runs, so this is also the longest wait for a first call.
const IDLE_POLL_MS = 1000;

type Props = { client: GatewayClient; sid: string; manifest: PluginManifest };
type Phase = 'off' | 'connecting' | 'on';
type Control = Props & { phase: Phase; error: string };

const titles: Record<Phase, string> = {
  off: 'Let the agent of this session use this app',
  connecting: 'Connecting the agent to this app…',
  on: 'The agent can use this app. Press to stop.',
};

function refusal(reason: unknown) {
  const status = reason instanceof GatewayError ? reason.status : undefined;
  if (status === 409) return 'Try again when this session is idle.';
  // The gateway keeps one owner of client extensions for each session.
  if (status === 403) return 'Another client controls this session. Stop its agent control and try again.';
  return 'Could not connect the agent. Try again.';
}

/** Installs one app’s tools in one session, only while the button is pressed. */
export function PluginAgent({ client, sid, manifest, onState }: Props & { onState?: (state: PluginState) => void }) {
  const active = useSessionActive();
  const [control, setControl] = useState<Control>({ client, sid, manifest, phase: 'off', error: '' });
  // Changing the app, session or gateway requires fresh consent.
  if (control.client !== client || control.sid !== sid || control.manifest.id !== manifest.id || control.manifest.digest !== manifest.digest ||
    control.manifest.disabled !== manifest.disabled) {
    setControl({ client, sid, manifest, phase: 'off', error: '' });
  }
  const grant = control.manifest;
  const enabled = !manifest.disabled && control.phase !== 'off';

  const execute = useEffectEvent(async (call: ClientCalls['calls'][number], signal: AbortSignal): Promise<ClientCallResult> => {
    if (!active || document.hidden || signal.aborted) {
      return { status: 'failure', error: { type: 'PluginError', message: 'Return to this session to use this app.' } };
    }
    try {
      const result = await workerCall(client, sid, grant, call, signal, onState);
      return { status: 'success', result };
    } catch (reason) {
      const message = reason instanceof Error ? reason.message : 'App command failed.';
      return { status: 'failure', error: { type: 'PluginError', message: message.slice(0, 256) } };
    }
  });

  useEffect(() => {
    if (!enabled) return;
    const transport = client.clientExtensions(sid, pluginExtensions(grant));
    const controller = new AbortController();
    const { signal } = controller;
    let timer: ReturnType<typeof setTimeout>;
    let lease: string | undefined;
    let failures = 0;
    let delay = FIRST_RECHECK_MS;
    const answers = new Map<string, { result: ClientCallResult; acknowledged: boolean }>();
    function update(phase: Phase, error = '') {
      if (!signal.aborted) setControl({ client, sid, manifest: grant, phase, error });
    }
    async function poll(leaseId: string) {
      while (!signal.aborted) {
        try {
          const { calls } = await transport.pending(leaseId, signal);
          if (signal.aborted) return;
          for (const key of answers.keys()) if (!calls.some(call => call.id === key)) answers.delete(key);
          const call = calls.find(item => !answers.get(item.id)?.acknowledged);
          failures = call ? failures : 0;
          if (!call) break;
          // Retry a lost acknowledgment with the same result, never with a second app change.
          const answer = answers.get(call.id) ?? { result: await execute(call, signal), acknowledged: false };
          if (signal.aborted) return;
          answers.set(call.id, answer);
          await transport.reply(leaseId, call.id, answer.result, signal);
          answer.acknowledged = true;
          failures = 0;
          delay = FIRST_RECHECK_MS;
        } catch {
          if (++failures >= 3) return update('off', 'The agent disconnected. Press Agent to reconnect.');
          break;
        }
      }
      if (signal.aborted) return;
      timer = setTimeout(() => { void poll(leaseId); }, failures ? RETRY_MS : delay);
      delay = Math.min(IDLE_POLL_MS, delay * 2);
    }
    function disconnect() {
      controller.abort();
      clearTimeout(timer);
      if (lease) void transport.release(lease).catch(() => {});
      lease = undefined;
    }
    function pageHide() {
      // A back/forward cache restore must require a new press.
      update('off');
      disconnect();
    }
    window.addEventListener('pagehide', pageHide);
    void transport.connect(signal).then(leaseId => {
      lease = leaseId;
      if (signal.aborted) return disconnect();
      update('on');
      void poll(leaseId);
    }, reason => update('off', refusal(reason)));
    return () => {
      window.removeEventListener('pagehide', pageHide);
      disconnect();
    };
  }, [enabled, client, sid, grant]);

  if (manifest.disabled) return null;
  return (
    <div className="flex min-w-0 flex-wrap items-center gap-(--layout-compact)">
      <Toggle
        pressed={enabled}
        aria-busy={control.phase === 'connecting'}
        title={titles[control.phase]}
        onPressedChange={pressed => setControl({ client, sid, manifest, phase: pressed ? 'connecting' : 'off', error: '' })}
      >
        Agent
      </Toggle>
      {control.error && <span role="alert" className="min-w-0 type-ui text-err-ink">{control.error}</span>}
    </div>
  );
}
