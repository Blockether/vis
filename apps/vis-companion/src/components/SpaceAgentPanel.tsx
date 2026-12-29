import { useMemo, useSyncExternalStore } from 'react';
import { bindSpaceAgent, type AuthenticatedSpaceAgentChannel } from '../lib/space-agent';
import { SpaceAgent } from './SpaceAgent';

interface SpaceAgentPanelProps {
  channel: AuthenticatedSpaceAgentChannel;
  // Labels are local data keyed by IDs, never taken from a wire frame.
  labels: ReadonlyMap<string, string>;
  file?: { scope: string; space: string; message: number; label: string };
}

const disconnected = () => null;

export function SpaceAgentPanel({ channel, labels, file }: SpaceAgentPanelProps) {
  const { current, subscribe } = useMemo(() => ({
    current: () => channel.current(),
    subscribe: (listener: () => void) => channel.subscribe(listener),
  }), [channel]);
  const pin = useSyncExternalStore(subscribe, current, disconnected);
  const view = useMemo(() => bindSpaceAgent(channel, pin), [channel, pin]);
  if (!view) return null;

  const bound = view.role === 'member' ? view.offer : view.ownerView;
  const { scope, space, agent } = bound;
  const audience = bound.audience.map(id => ({ id, label: labels.get(id) ?? id }));
  const context = { scope, space, agent, audience, agentLabel: labels.get(agent) ?? agent };
  const entries = view.entries.map(entry => ({ ...entry, kind: 'agent' as const }));
  const history = { scope, entries, readFile: view.readFile };
  if (view.role === 'owner') {
    return <SpaceAgent key={view.revision} context={context} role="owner" history={history} />;
  }

  const message = view.offer.message;
  const reviewedFile = message !== undefined && file?.scope === scope && file.space === space &&
    file.message === message && file.label.trim() !== '' ? file : undefined;

  return <SpaceAgent key={view.revision} context={context} role="member" port={view.port}
    fileRequired={message !== undefined} sent={view.sent()} file={reviewedFile} history={history} />;
}
